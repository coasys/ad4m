/**
 * The containment scope `{ id }`: a read follows the relations of the classes that implement the
 * built-in `Container`, and a create puts the record under the parent through it.
 */
import { Container } from "../perspectives/Container";
import { space } from "../query/testSpace";
import { Ad4mModel } from "./Ad4mModel";
import { HasMany, Model, Property } from "./decorators";
import { resolveParentPredicate } from "./parent";
import { lowerQuery } from "./sparql-mapper";
import { isContainedScope } from "./types";

@Model({ name: "ScopedNote" })
class ScopedNote extends Ad4mModel {
  @Property({ through: "test://note_body" })
  body: string = "";
}

@Model({ name: "ScopedTask" })
class ScopedTask extends Ad4mModel {
  @Property({ through: "test://task_title" })
  title: string = "";
}

@Model({ name: "ScopedFolder", implements: [Container] })
class ScopedFolder extends Ad4mModel {
  @HasMany({ through: "test://holds", alias: { Container: "children" } })
  entries: string[] = [];
}

/** A folder that holds a note through its own relation, and a note under that note by `has_child`. */
function nested() {
  const s = space();
  s.create(ScopedNote, "test://n/1", { body: "in the folder" });
  s.create(ScopedNote, "test://n/2", { body: "below it" });
  s.create(ScopedNote, "test://n/3", { body: "elsewhere" });
  s.create(ScopedFolder, "test://f/1", { entries: ["test://n/1"] });
  s.link("test://n/1", "ad4m://has_child", "<test://n/2>");
  return s;
}
const bodies = async (parent: any) =>
  (await ScopedNote.findAll(nested().perspective, { parent })).map((note) => note.body);

describe("containment scope { id }", () => {
  it("reads the children through the relations of each Container class", async () => {
    expect(await bodies({ id: "test://f/1" })).toEqual(["in the folder"]);
    expect(await bodies({ id: "test://n/1" })).toEqual(["below it"]);
  });

  it("is the scope with an id and nothing else", () => {
    expect(isContainedScope({ id: "ad4m://p" })).toBe(true);
  });

  it("is one scope over a union", () => {
    expect(lowerQuery([ScopedNote, ScopedTask], { parent: { id: "ad4m://p" } }).walk).toEqual({
      ids: ["ad4m://p"],
      edges: lowerQuery([ScopedNote], { parent: { id: "ad4m://p" } }).walk!.edges,
    });
  });

  it("names no single predicate, so the resolver for writes refuses it", () => {
    expect(() => resolveParentPredicate({ id: "ad4m://p" }, ScopedNote)).toThrow(
      "containment scope",
    );
    expect(isContainedScope({ id: "x", predicate: "p" })).toBe(false);
    expect(isContainedScope({ ids: ["x"] } as any)).toBe(false);
  });
});

describe("create({ parent: { id } })", () => {
  it("puts the record under the parent through the built-in Container", async () => {
    const calls: any[][] = [];
    const client: any = new Proxy({}, {
      get: (_t, key) => async (...args: any[]) => {
        calls.push([key, ...args]);
        return true;
      },
    });
    const { PerspectiveProxy } = await import("../perspectives/PerspectiveProxy");
    const proxy = new PerspectiveProxy({ uuid: "p" } as any, client);
    const note = await ScopedNote.create(proxy as any, { body: "hi" }, {
      parent: { id: "ad4m://p" },
      batchId: "b",
    });
    // One create op; the executor links it under the parent through the Container.
    expect(calls).toEqual([
      [
        "mutate",
        "p",
        [{ op: "create", class: expect.stringContaining("ScopedNote"), id: note.id, values: { body: "hi" }, parent: { id: "ad4m://p" } }],
        { batch: "b" },
      ],
    ]);
  });
});

describe("containment traversal { ids } with no predicate", () => {
  it("walks up through the containment relations", async () => {
    const s = nested();
    const found = await ScopedFolder.findAll(s.perspective, {
      parent: { ids: ["test://n/2"], direction: "in", transitive: true, maxDepth: 3 },
    });
    expect(found.map((folder) => folder.id)).toEqual(["test://f/1"]);
  });

  it("a traversal over a predicate reads only that predicate", async () => {
    expect(await bodies({ ids: ["test://f/1"], predicate: "ad4m://has_child", transitive: true })).toEqual([]);
    expect(await bodies({ ids: ["test://n/1"], predicate: "ad4m://has_child", transitive: true })).toEqual([
      "below it",
    ]);
  });
});
