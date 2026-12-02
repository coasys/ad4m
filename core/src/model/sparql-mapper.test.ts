/**
 * The mapper gives the instances `model_query` gives.
 *
 * Two golden files hold the proof, so each side runs its own code:
 *
 * - `__fixtures__/sparql-mapper.queries.json`: written here. The shapes of the classes below, the
 *   `model_query` input of each case as the SDK sends it, and the SPARQL the mapper sends.
 * - `__fixtures__/sparql-mapper.results.json`: written by the executor test
 *   `perspectives::model_query::sparql_mapper_golden_tests`. It loads the shapes into a store,
 *   adds links, runs each SPARQL query as `querySparql` does, and runs each case with
 *   `model_query`.
 *
 * Here the mapper runs on the rows of the store and its instances must equal those of
 * `model_query`. To write the files again, set `UPDATE_GOLDEN=1` and run this test, then the
 * executor test, until neither file changes (an include needs the ids of the read before it).
 */

import { readFileSync, writeFileSync } from "fs";
import { join } from "path";
import { Ad4mModel } from "./Ad4mModel";
import { BelongsToOne, Flag, HasMany, HasOne, Model, Optional, Property } from "./decorators";
import { findBySparql, SparqlRead } from "./sparql-mapper";

@Model({ name: "Person" })
class Person extends Ad4mModel {
  @Flag({ through: "ns://kind", value: "ns://person" })
  kind: string = "";
  @Optional({ through: "ns://name" })
  name: string = "";
}

@Model({ name: "Comment" })
class Comment extends Ad4mModel {
  @Flag({ through: "ns://kind", value: "ns://comment_kind" })
  kind: string = "";
  @Optional({ through: "ns://body" })
  body: string = "";
  @BelongsToOne(() => Task, { through: "ns://comment" })
  task?: string;
}

@Model({ name: "Task" })
class Task extends Ad4mModel {
  @Flag({ through: "ns://kind", value: "ns://task" })
  kind: string = "";
  @Property({ through: "ns://title", required: true })
  title: string = "";
  @Optional({ through: "ns://rank" })
  rank: number = 0;
  @Optional({ through: "ns://done" })
  done: boolean = false;
  @HasMany({ through: "ns://tag" })
  tags: string[] = [];
  @HasOne(() => Person, { through: "ns://owner" })
  owner?: string;
  @HasMany(() => Comment, { through: "ns://comment" })
  comments: string[] = [];
}

const CLASSES = { Person, Comment, Task };

const CASES: { name: string; model: keyof typeof CLASSES; read: SparqlRead }[] = [
  { name: "all", model: "Task", read: {} },
  { name: "title", model: "Task", read: { where: { title: "second" } } },
  { name: "oneOf", model: "Task", read: { where: { rank: [1, 3] } } },
  { name: "boolean", model: "Task", read: { where: { done: true } } },
  { name: "id", model: "Task", read: { where: { id: ["ns://t/1", "ns://t/3"] } } },
  { name: "rankPage", model: "Task", read: { order: { rank: "DESC" }, offset: 1, limit: 2 } },
  { name: "newest", model: "Task", read: { order: { createdAt: "DESC" }, limit: 2 } },
  { name: "parent", model: "Task", read: { parent: { id: "ns://project", predicate: "ns://has_task" } } },
  { name: "include", model: "Task", read: { include: { owner: true, comments: true } } },
  { name: "reverse", model: "Comment", read: { include: { task: true } } },
];

const queriesPath = join(__dirname, "__fixtures__/sparql-mapper.queries.json");
const resultsPath = join(__dirname, "__fixtures__/sparql-mapper.results.json");
const readGolden = (path: string, empty: any) => {
  try {
    return JSON.parse(readFileSync(path, "utf8"));
  } catch (error) {
    if (process.env.UPDATE_GOLDEN) return empty;
    throw error;
  }
};

/**
 * The fields of an instance, with included instances as plain objects of their fields.
 *
 * `comments` is compared as a set: the mapper gives a typed to-many relation in the order of its
 * links, and `model_query` gives it in the order its getter returns the rows, which is free.
 */
function fieldsOf(value: any, name?: string): any {
  if (Array.isArray(value)) {
    const members = value.map((v) => fieldsOf(v));
    return name === "comments" ? members.sort((a, b) => String(a.id ?? a).localeCompare(String(b.id ?? b))) : members;
  }
  if (!(value instanceof Ad4mModel)) return value;
  const out: Record<string, unknown> = { class: value.constructor.name, id: value.id };
  for (const key of Object.keys(value)) {
    const field = (value as any)[key];
    if (key.startsWith("_") || field === undefined) continue;
    out[key] = fieldsOf(field, key);
  }
  return out;
}

describe("findBySparql", () => {
  const results = readGolden(resultsPath, { results: {}, instances: {} });
  const sent: string[] = [];
  const perspective = {
    querySparql: async (query: string) => {
      sent.push(query);
      const rows = results.results[query];
      if (rows) return rows;
      if (process.env.UPDATE_GOLDEN) return [];
      throw new Error(`The executor did not run this query:\n${query}`);
    },
  } as any;

  it.each(CASES)("gives what model_query gives: $name", async ({ name, model, read }) => {
    const cls = CLASSES[model] as any;
    const found = await findBySparql(cls, perspective, read);
    if (process.env.UPDATE_GOLDEN) return;
    const expected = cls.parseModelResult(perspective, { instances: results.instances[name] }, read.include);
    expect(expected.length).toBeGreaterThan(0);
    expect(found.map((v: unknown) => fieldsOf(v))).toEqual(expected.map((v: unknown) => fieldsOf(v)));
  });

  afterAll(() => {
    // As JSON, so a field set to `undefined` reads as absent.
    const golden = JSON.parse(JSON.stringify({
      shapes: Object.fromEntries(
        Object.entries(CLASSES).map(([name, cls]) => [name, (cls as any).generateSHACL().shape.toJSON()]),
      ),
      cases: CASES.map(({ name, model, read }) => ({
        name,
        ...(CLASSES[model] as any).prepareModelQueryParams(read),
      })),
      queries: [...new Set(sent)],
    }));
    if (process.env.UPDATE_GOLDEN) writeFileSync(queriesPath, JSON.stringify(golden, null, 2) + "\n");
    else expect(golden).toEqual(readGolden(queriesPath, golden));
  });
});

describe("sparql-mapper", () => {
  const perspective = { querySparql: async () => [] } as any;

  it.each([
    [{ count: true }, "unsupported query keys: count"],
    [{ where: { tags: "ns://x" } }, "Task.tags is not a single-valued property"],
    [{ where: { rank: { gt: 1 } } }, "`where` takes a value or a list of values"],
    [{ order: { rank: "ASC", title: "ASC" } }, "`order` takes one key"],
    [{ parent: { id: "ns://p> } #", predicate: "ns://has_task" } }, "is not an IRI"],
    [{ linkStatus: "local" }, 'linkStatus "local" is not supported'],
    [{ include: { tags: true } }, 'include "tags" needs a relation with one target class'],
  ])("refuses %j", async (read, message) => {
    const found = findBySparql(Task, { querySparql: async () => [{ source: "ns://t/1" }] } as any, read as any);
    await expect(found).rejects.toThrow(message);
  });

  it("refuses a read of local evidence on a perspective with more than one owner", async () => {
    const shared = { ...perspective, owners: ["did:a", "did:b"] };
    await expect(findBySparql(Task, shared)).rejects.toThrow('needs linkStatus "shared"');
    await expect(findBySparql(Task, shared, { linkStatus: "shared" })).resolves.toEqual([]);
  });

  it("refuses an abstract class", async () => {
    @Model({ name: "Titled", abstract: true })
    class Titled extends Ad4mModel {
      @Property({ through: "ns://title", required: true })
      title: string = "";
    }
    await expect(findBySparql(Titled, perspective)).rejects.toThrow("is an abstract class");
  });

  it("refuses a class that the type index does not hold", async () => {
    @Model({ name: "Loose" })
    class Loose extends Ad4mModel {
      @Optional({ through: "ns://name" })
      name: string = "";
    }
    await expect(findBySparql(Loose, perspective)).rejects.toThrow("no flag and no required property");
  });
});
