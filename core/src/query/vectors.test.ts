/**
 * The query vectors: a dataset, a query object and the rows that it must give, run against an
 * in-process SPARQL store with the layout of ADAM (`testSpace.ts`).
 *
 * `__fixtures__/query.vectors.json` holds the vectors. The queries are in the query object of the
 * compiler (`ir.ts`). A `live` case also makes writes after the query opens.
 *
 * To compare rows:
 *
 * - `{ count, contains? }`: how many rows, and ids that must be among them.
 * - `{ rows, ordered?, inOrder? }`: the rows by `id`, in order when `ordered`, else as a set. Each
 *   expected row names only the fields that it checks. A field expected `null` has no value. A nested
 *   list is compared as a set, or in order when its key is in `inOrder`.
 */
import { readFileSync } from 'node:fs';
import { join } from 'node:path';

import { Ad4mModel } from '../model/Ad4mModel';
import { BelongsToOne, Flag, getRelationsMetadata, HasMany, HasOne, Model, Property } from '../model/decorators';
import type { LiveQuery } from '../perspectives/LiveQuery';
import type { ReadQuery } from './ir';
import { instancesOf, readRows, type ReadResult, watchRows } from './read';
import type { ModelClass } from './shape';
import { AGENT, space, term } from './testSpace';

const at = (name: string) => `we://module/query-vectors/${name}`;
const flag = (value: string) => ({ through: 'we://flag', value: at(value) });

@Model({ name: 'Person' })
class Person extends Ad4mModel {
  @Flag(flag('person')) flag: string = '';
  @Property({ through: at('name') }) name: string = '';
  @Property({ through: at('age') }) age?: number;
}

@Model({ name: 'Review' })
class Review extends Ad4mModel {
  @Flag(flag('review')) flag: string = '';
  @Property({ through: at('stars') }) stars?: number;
  @Property({ through: at('text') }) text: string = '';
  @BelongsToOne({ through: at('reviews'), target: () => Book }) book?: string;
}

@Model({ name: 'Book' })
class Book extends Ad4mModel {
  @Flag(flag('book')) flag: string = '';
  @Property({ through: at('genre') }) genre: string = '';
  @Property({ through: at('keywords') }) keywords?: unknown;
  @Property({ through: at('pages') }) pages?: number;
  @Property({ through: at('published') }) published: string = '';
  @Property({ through: at('title') }) title: string = '';
  @HasOne({ through: at('written_by'), target: () => Person }) writtenBy?: string;
  @HasMany({ through: at('reviews'), target: () => Review }) reviews: string[] = [];
}

@Model({ name: 'Pamphlet' })
class Pamphlet extends Ad4mModel {
  @Flag(flag('pamphlet')) flag: string = '';
  @Property({ through: at('pages') }) pages?: number;
  @Property({ through: at('title') }) title: string = '';
}

@Model({ name: 'Section' })
class Section extends Ad4mModel {
  @Flag(flag('section')) flag: string = '';
  @Property({ through: at('rank') }) rank?: number;
  @Property({ through: at('title') }) title: string = '';
  @BelongsToOne({ through: at('subsections'), target: () => Section }) parent?: string;
  @HasMany({ through: at('subsections'), target: () => Section }) subsections: string[] = [];
}

@Model({ name: 'Shelf' })
class Shelf extends Ad4mModel {
  @Flag(flag('shelf')) flag: string = '';
  @Property({ through: at('name') }) name: string = '';
  @HasOne({ through: at('featured'), target: () => Book }) featured?: string;
  @HasMany({ through: at('items'), polymorphic: true, ordering: { strategy: 'linkedList' } }) items: string[] = [];
}

const MODELS: Record<string, ModelClass> = { Book, Pamphlet, Person, Review, Section, Shelf };

type Fields = Record<string, unknown>;

type Expectation =
  | { count: number; contains?: string[] }
  | { rows: Fields[]; ordered?: boolean; inOrder?: string[] };

type Write =
  | { op: 'create'; entity: string; id: string; fields: Fields }
  | { op: 'update'; entity: string; id: string; fields: Fields }
  | { op: 'delete'; entity: string; id: string }
  | { op: 'add'; entity: string; id: string; relation: string; target: string };

interface Vector {
  id: string;
  level: string;
  entities: string[];
  /** The query stays open while the writes happen. */
  live: boolean;
  query: ReadQuery;
  expect: Expectation;
  then?: { writes: Write[]; expect: Expectation };
}

const file = JSON.parse(readFileSync(join(__dirname, '__fixtures__/query.vectors.json'), 'utf8')) as {
  invoker: string;
  dataset: Array<{ entity: string; id: string; fields: Fields; relations?: Record<string, string[]> }>;
  cases: Vector[];
};

/** The vector file with its invoker replaced by the agent that writes the test links. */
const asAgent = <T>(value: T): T => JSON.parse(JSON.stringify(value).split(JSON.stringify(file.invoker)).join(`"${AGENT}"`));

function seeded() {
  const made = space();
  for (const record of asAgent(file.dataset)) made.create(MODELS[record.entity], record.id, record.fields);
  for (const record of file.dataset) {
    for (const [relation, ids] of Object.entries(record.relations ?? {})) {
      const predicate = made.predicateOf(MODELS[record.entity], relation);
      for (const id of ids) made.link(record.id, predicate, `<${id}>`);
    }
  }
  return made;
}

function write(made: ReturnType<typeof space>, change: Write) {
  const model = MODELS[change.entity];
  if (change.op === 'create') made.create(model, change.id, change.fields);
  else if (change.op === 'delete') made.destroy(change.id);
  else if (change.op === 'add') made.link(change.id, made.predicateOf(model, change.relation), `<${change.target}>`);
  else {
    for (const [field, value] of Object.entries(change.fields)) {
      const predicate = made.predicateOf(model, field);
      made.remove((link) => link.s === change.id && link.p === predicate);
      const related = getRelationsMetadata(model)[field] !== undefined;
      made.link(change.id, predicate, related ? `<${value as string}>` : term(value));
    }
  }
}

const absent = (value: unknown) => value === undefined || value === null || value === '';

const idOf = (value: unknown): string =>
  typeof value === 'string' ? value : String((value as { id?: unknown } | null)?.id ?? '');

const byId = (a: unknown, b: unknown) => (idOf(a) < idOf(b) ? -1 : idOf(a) > idOf(b) ? 1 : 0);

/** The fields of `actual` that `expected` names, in the shape of `expected`. */
function project(actual: unknown, expected: unknown, inOrder: ReadonlySet<string>, key = ''): unknown {
  if (Array.isArray(expected)) {
    if (!Array.isArray(actual)) return actual;
    const list = inOrder.has(key) ? actual : [...actual].sort(byId);
    return list.map((entry, i) => project(entry, expected[i] ?? { id: '' }, inOrder));
  }
  if (expected && typeof expected === 'object') {
    if (!actual || typeof actual !== 'object') return actual;
    return Object.fromEntries(
      Object.entries(expected).map(([field, value]) => [
        field,
        project((actual as Fields)[field], value, inOrder, field),
      ]),
    );
  }
  return absent(actual) ? null : actual;
}

/**
 * `expected` with each list that has no checked order sorted by id. A vector names the class of a row
 * by its entity. The compiler names it by its class IRI.
 */
function canonical(expected: unknown, inOrder: ReadonlySet<string>, key = ''): unknown {
  if (key === '__subjectClass') return MODELS[expected as string].queriedAs();
  if (Array.isArray(expected)) {
    const entries = expected.map((entry) => canonical(entry, inOrder));
    return inOrder.has(key) ? entries : entries.sort(byId);
  }
  if (!expected || typeof expected !== 'object') return expected;
  return Object.fromEntries(Object.entries(expected).map(([k, v]) => [k, canonical(v, inOrder, k)]));
}

function expectRows(rows: unknown[], expectation: Expectation) {
  if ('count' in expectation) {
    const ids = rows.map(idOf);
    expect(ids).toHaveLength(expectation.count);
    expect(ids).toEqual(expect.arrayContaining(expectation.contains ?? []));
    return;
  }
  const inOrder = new Set(expectation.inOrder ?? []);
  const wanted = expectation.rows.map((row) => canonical(row, inOrder));
  const actual = [...rows];
  if (!expectation.ordered) {
    wanted.sort(byId);
    actual.sort(byId);
  }
  expect(actual).toHaveLength(wanted.length);
  expect(actual.map((row, i) => project(row, wanted[i], inOrder))).toEqual(wanted);
}

/** Wait until `assertion` passes. A live query reports its new rows after the writes. */
async function eventually(assertion: () => void): Promise<void> {
  const deadline = Date.now() + 5000;
  for (;;) {
    try {
      return assertion();
    } catch (error) {
      if (Date.now() > deadline) throw error;
      await new Promise((resolve) => setTimeout(resolve, 10));
    }
  }
}

const modelsOf = (vector: Vector) => vector.entities.map((name) => MODELS[name]);

describe('the query vectors', () => {
  it('has the vectors', () => {
    expect(file.cases.length).toBeGreaterThan(90);
    expect(file.cases.filter((c) => c.level === 'live')).toHaveLength(10);
  });

  it.each(file.cases.filter((c) => !c.live).map((c) => [c.id, c] as const))('%s', async (_id, vector) => {
    const made = seeded();
    const query = asAgent(vector.query);
    const read = async () => {
      const result = await readRows(modelsOf(vector), made.perspective, query);
      return instancesOf(made.perspective, result, query);
    };
    const rows = await read();
    expectRows(rows, asAgent(vector.expect));
    if (!vector.then) return;
    // A one-time read: the rows that a caller has do not follow the writes.
    for (const change of vector.then.writes) write(made, change);
    expectRows(rows, vector.then.expect);
    expect(made.watching()).toBe(0);
  });

  it.each(file.cases.filter((c) => c.live).map((c) => [c.id, c] as const))('%s', async (_id, vector) => {
    const made = seeded();
    const query = asAgent(vector.query);
    const opened: LiveQuery<unknown[]> = watchRows(modelsOf(vector), made.perspective, query, (result: ReadResult) =>
      instancesOf(made.perspective, result, query),
    );
    try {
      expectRows(await opened.first, asAgent(vector.expect));
      expect(opened.getSnapshot().initial).toBe(true);
      for (const change of vector.then!.writes) write(made, change);
      made.publish();
      await eventually(() => {
        expectRows(opened.getSnapshot().data!, asAgent(vector.then!.expect));
        expect(opened.getSnapshot().initial).toBe(false);
      });
    } finally {
      opened.dispose();
    }
    expect(made.watching()).toBe(0);
  });
});
