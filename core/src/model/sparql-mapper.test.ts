/**
 * The mapper gives the instances that the model query of the executor gives.
 *
 * `__fixtures__/sparql-mapper.results.json` holds the instances that the executor gave for each case,
 * on the links below. Here the compiler runs the same cases on a SPARQL store with the same links
 * (`../query/testSpace`), and its instances must equal those.
 */
import { readFileSync } from 'fs';
import { join } from 'path';
import { AGENT, space, term } from '../query/testSpace';
import { Ad4mModel } from './Ad4mModel';
import { BelongsToOne, Flag, HasMany, HasOne, Model, Optional, Property } from './decorators';
import type { Query } from './types';

@Model({ name: 'Person' })
class Person extends Ad4mModel {
  @Flag({ through: 'ns://kind', value: 'ns://person' })
  kind: string = '';
  @Optional({ through: 'ns://name' })
  name: string = '';
}

@Model({ name: 'Comment' })
class Comment extends Ad4mModel {
  @Flag({ through: 'ns://kind', value: 'ns://comment_kind' })
  kind: string = '';
  @Optional({ through: 'ns://body' })
  body: string = '';
  @BelongsToOne(() => Task, { through: 'ns://comment' })
  task?: string;
}

@Model({ name: 'Task' })
class Task extends Ad4mModel {
  @Flag({ through: 'ns://kind', value: 'ns://task' })
  kind: string = '';
  @Property({ through: 'ns://title', required: true })
  title: string = '';
  @Optional({ through: 'ns://rank' })
  rank: number = 0;
  @Optional({ through: 'ns://done' })
  done: boolean = false;
  @HasMany({ through: 'ns://tag' })
  tags: string[] = [];
  @HasOne(() => Person, { through: 'ns://owner' })
  owner?: string;
  @HasMany(() => Comment, { through: 'ns://comment' })
  comments: string[] = [];
}

const CASES: { name: string; model: typeof Person | typeof Comment | typeof Task; query: Query }[] = [
  { name: 'all', model: Task, query: {} },
  { name: 'title', model: Task, query: { where: { title: 'second' } } },
  { name: 'oneOf', model: Task, query: { where: { rank: [1, 3] } } },
  { name: 'boolean', model: Task, query: { where: { done: true } } },
  { name: 'id', model: Task, query: { where: { id: ['ns://t/1', 'ns://t/3'] } } },
  { name: 'rankPage', model: Task, query: { order: { rank: 'DESC' }, offset: 1, limit: 2 } },
  { name: 'newest', model: Task, query: { order: { createdAt: 'DESC' }, limit: 2 } },
  { name: 'parent', model: Task, query: { parent: { id: 'ns://project', predicate: 'ns://has_task' } } },
  { name: 'include', model: Task, query: { include: { owner: true, comments: true } } },
  { name: 'reverse', model: Comment, query: { include: { task: true } } },
];

/** The links, in the order of their times. A target that is text, a number or a boolean is a literal. */
const DATA: [string, string, unknown][] = [
  ['ns://p/1', 'ns://kind', '<ns://person>'],
  ['ns://p/1', 'ns://name', 'Ada'],
  ['ns://t/1', 'ns://kind', '<ns://task>'],
  ['ns://t/1', 'ns://title', 'draft'],
  ['ns://t/1', 'ns://rank', 1],
  ['ns://t/1', 'ns://done', false],
  ['ns://t/1', 'ns://tag', '<ns://tags/a>'],
  ['ns://t/1', 'ns://tag', 'plain text'],
  ['ns://t/1', 'ns://tag', '<ns://tags/a>'],
  ['ns://t/1', 'ns://owner', '<ns://p/1>'],
  ['ns://t/2', 'ns://kind', '<ns://task>'],
  ['ns://t/2', 'ns://title', 'second'],
  ['ns://t/2', 'ns://rank', 3],
  ['ns://t/2', 'ns://done', true],
  // Not a Person, so the typed relation does not hold it.
  ['ns://t/2', 'ns://owner', '<ns://nobody>'],
  // The later values win.
  ['ns://t/1', 'ns://title', 'first "quoted"\nline \\ é'],
  ['ns://t/1', 'ns://done', true],
  ['ns://t/3', 'ns://kind', '<ns://task>'],
  ['ns://t/3', 'ns://title', 'third'],
  ['ns://t/4', 'ns://kind', '<ns://task>'],
  ['ns://t/4', 'ns://title', 'fourth'],
  ['ns://t/4', 'ns://rank', 2.5],
  // No title, so not a Task.
  ['ns://t/5', 'ns://kind', '<ns://task>'],
  ['ns://c/1', 'ns://kind', '<ns://comment_kind>'],
  ['ns://c/1', 'ns://body', 'one'],
  ['ns://c/2', 'ns://kind', '<ns://comment_kind>'],
  ['ns://c/2', 'ns://body', 'two'],
  ['ns://t/1', 'ns://comment', '<ns://c/2>'],
  ['ns://t/1', 'ns://comment', '<ns://c/1>'],
  ['ns://t/1', 'ns://comment', '<ns://not_a_comment>'],
  ['ns://project', 'ns://has_task', '<ns://t/3>'],
  ['ns://project', 'ns://has_task', '<ns://t/1>'],
  ['ns://project', 'ns://has_task', '<ns://not_a_task>'],
];

function stored() {
  const s = space();
  for (const [cls, ids] of [
    [Person, ['ns://p/1']],
    [Task, ['ns://t/1', 'ns://t/2', 'ns://t/3', 'ns://t/4']],
    [Comment, ['ns://c/1', 'ns://c/2']],
  ] as const) {
    for (const id of ids) s.type(cls, id);
  }
  DATA.forEach(([source, predicate, target], time) => {
    const object = typeof target === 'string' && target.startsWith('<') ? target : term(target);
    s.link(source, predicate, object, { time, author: AGENT });
  });
  // A forged link is not admitted, so no read shows it.
  s.link('ns://t/3', 'ns://rank', term(9), { time: DATA.length, valid: false });
  return s;
}

/** The golden instances, with their authors and times as this store has them. */
function golden(): Record<string, unknown[]> {
  const text = readFileSync(join(__dirname, '__fixtures__/sparql-mapper.results.json'), 'utf8')
    .split('did:test:author')
    .join(AGENT)
    // Link `i` of the golden store is at 1700000010000 + i milliseconds; here it is at second `i`.
    .replace(/2023-11-14T22:13:\d\d\.\d{3}Z/g, (at) =>
      // The store gives a time with no fraction of a second when it has none.
      new Date(Date.UTC(2026, 0, 1, 0, 0, Date.parse(at) - 1_700_000_010_000)).toISOString().replace('.000Z', 'Z'),
    );
  return JSON.parse(text).instances;
}

/**
 * The fields of an instance, with included instances as plain objects of their fields. The order of
 * `comments` is free in the model query, so it is compared as a set.
 */
function fieldsOf(value: any, name?: string): any {
  if (Array.isArray(value)) {
    const members = value.map((v) => fieldsOf(v));
    return name === 'comments' ? members.sort((a, b) => String(a.id ?? a).localeCompare(String(b.id ?? b))) : members;
  }
  if (!(value instanceof Ad4mModel)) return value;
  const out: Record<string, unknown> = { class: value.constructor.name, id: value.id };
  for (const key of Object.keys(value)) {
    const field = (value as any)[key];
    if (key.startsWith('_') || field === undefined) continue;
    out[key] = fieldsOf(field, key);
  }
  return out;
}

describe('findBySparql', () => {
  const expected = golden();

  it.each(CASES)('gives what the model query gave: $name', async ({ name, model, query }) => {
    const { perspective } = stored();
    const cls = model as typeof Ad4mModel;
    const found = await cls.findAll(perspective, query);
    const wanted = cls.parseModelResult(perspective, { instances: expected[name] }, query.include);
    expect(wanted.length).toBeGreaterThan(0);
    expect(found.map((v) => fieldsOf(v))).toEqual(wanted.map((v) => fieldsOf(v)));
  });
});
