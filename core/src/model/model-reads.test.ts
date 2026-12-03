/**
 * The reads of `Ad4mModel`, through the query compiler, against a SPARQL store with the layout of
 * ADAM (`../query/testSpace`).
 */
import type { LiveQuery, Snapshot } from '../perspectives/LiveQuery';
import { AGENT, OTHER, space } from '../query/testSpace';
import { PREFIXES } from '../query/terms';
import { Ad4mModel } from './Ad4mModel';
import { BelongsToMany, BelongsToOne, Flag, HasMany, HasOne, Model, Property } from './decorators';
import { createCatalog } from '../query/shape';
import { findBySparql, lowerQuery } from './sparql-mapper';
import type { Page } from './types';

@Model({ name: 'ReadStep' })
class Step extends Ad4mModel {
  @Flag({ through: 'read://kind', value: 'read://step' })
  kind: string = '';
  @Property({ through: 'read://text' })
  text: string = '';
}

@Model({ name: 'ReadMethod' })
class Method extends Ad4mModel {
  @Flag({ through: 'read://kind', value: 'read://method' })
  kind: string = '';
  @Property({ through: 'read://title' })
  title: string = '';
  @HasMany(() => Step, { through: 'read://step-of' })
  steps: Step[] = [];
}

describe('a relation quantifier in a where', () => {
  /** `mine` has a step that I linked. `theirs` has a step that another agent linked. `bare` has none. */
  function methods() {
    const s = space();
    s.create(Step, 'read://step/boil', { text: 'boil' }, { time: 1 });
    s.create(Step, 'read://step/fry', { text: 'fry' }, { time: 2 });
    s.create(Method, 'read://method/mine', { title: 'mine', steps: ['read://step/boil'] }, { time: 3 });
    s.create(Method, 'read://method/theirs', { title: 'theirs' }, { time: 4 });
    s.link('read://method/theirs', 'read://step-of', '<read://step/fry>', { time: 5, author: OTHER });
    s.create(Method, 'read://method/bare', { title: 'bare' }, { time: 6 });
    return s;
  }

  it.each([
    [{ steps: { some: {} } }, ['mine', 'theirs']],
    [{ steps: { some: { text: 'fry' } } }, ['theirs']],
    [{ steps: { none: {} } }, ['bare']],
    [{ steps: { none: { text: 'fry' } } }, ['mine', 'bare']],
    [{ steps: { some: {}, author: OTHER } }, ['theirs']],
    [{ steps: { none: {}, author: OTHER } }, ['mine', 'bare']],
    // Beside: `some` takes the author, and `none` does not.
    [{ steps: { some: {} }, author: AGENT }, ['mine']],
    [{ steps: { none: { text: 'fry' } }, author: AGENT }, ['mine', 'bare']],
  ] as Array<[any, string[]]>)('%j', async (where, expected) => {
    const found = await Method.findAll(methods().perspective, { where });
    expect(found.map((m) => m.title)).toEqual(expected);
  });

  it('refuses a quantifier with another operator', async () => {
    await expect(
      Method.findAll(methods().perspective, { where: { steps: { some: {}, not: 'x' } } as any }),
    ).rejects.toThrow('ad4m query: `some` or `none` with `not` on steps');
  });
});

@Model({ name: 'ReadRecipe' })
class Recipe extends Ad4mModel {
  @Flag({ through: 'read://kind', value: 'read://recipe' })
  kind: string = '';
  @Property({ through: 'read://name' })
  name: string = '';
  @Property({ through: 'read://rating' })
  rating: number = 0;
  @HasMany({ through: 'read://ingredient' })
  ingredients: string[] = [];
}

@Model({ name: 'ReadIngredient' })
class Ingredient extends Ad4mModel {
  @Flag({ through: 'read://kind', value: 'read://ingredient-kind' })
  kind: string = '';
  @BelongsToMany(() => Recipe, { through: 'read://ingredient' })
  recipes: Recipe[] = [];
}

/** Four recipes: one a second after the other, and one that another agent wrote. */
function kitchen() {
  const s = space();
  const add = (n: number, name: string, rating: number, author = AGENT) =>
    s.create(Recipe, `read://r/${n}`, { name, rating }, { time: n, author });
  add(1, 'Pasta', 5);
  add(2, 'Soup', 3);
  add(3, 'Bread', 4);
  add(4, 'Salad', 2, OTHER);
  return s;
}

const at = (seconds: number) => Date.UTC(2026, 0, 1, 0, 0, seconds);

describe('`author` in a where', () => {
  /** My three recipes. Another agent added a name to the first, and other links to the second and the third. */
  function written() {
    const s = space();
    s.create(Recipe, 'read://mine/1', { rating: 1 }, { time: 1 });
    s.link('read://mine/1', 'read://name', '"Forged"', { time: 10, author: OTHER });
    s.create(Recipe, 'read://mine/2', { name: 'Own' }, { time: 2 });
    s.link('read://mine/2', 'read://rating', '5', { time: 11, author: OTHER });
    s.create(Recipe, 'read://mine/3', { name: 'All', rating: 5 }, { time: 3 });
    s.link('read://mine/3', 'read://ingredient', '<read://i/salt>', { time: 12, author: OTHER });
    return s;
  }

  it.each([
    // Nested: who wrote the link.
    [{ name: { eq: 'Forged', author: OTHER } }, ['read://mine/1']],
    [{ name: { eq: 'Forged', author: AGENT } }, []],
    // Beside: that agent made the instance and wrote the link.
    [{ name: 'Forged', author: AGENT }, []],
    [{ name: 'Forged', author: OTHER }, []],
    [{ name: 'Own', author: AGENT }, ['read://mine/2']],
    [{ name: 'Own', rating: 5, author: AGENT }, []],
    [{ name: 'All', rating: 5, author: AGENT }, ['read://mine/3']],
    [{ name: 'All', ingredients: 'read://i/salt', author: AGENT }, []],
    [{ name: { eq: 'All', author: OTHER }, author: AGENT }, []],
    // The author of one object does not go into its AND, and a bare author is the instance author.
    [{ name: 'Own', author: AGENT, AND: [{ rating: 5 }] }, ['read://mine/2']],
    [{ author: OTHER }, []],
    // A test on the time of the instance does not change what the author tests ask.
    [{ name: { eq: 'Own', author: AGENT }, timestamp: { gt: 0 } }, ['read://mine/2']],
    [{ name: 'Own', author: AGENT, timestamp: { gt: 0 } }, ['read://mine/2']],
  ] as Array<[any, string[]]>)('%j', async (where, expected) => {
    const found = await Recipe.findAll(written().perspective, { where });
    expect(found.map((r) => r.id)).toEqual(expected);
  });

  it('refuses an author test on a time, which is not stored as links', async () => {
    await expect(Recipe.findAll(written().perspective, { where: { timestamp: { author: AGENT } } })).rejects.toThrow(
      /ad4m query: an author test on ReadRecipe\.createdAt, which is not stored as links/,
    );
  });
});
const names = (results: Recipe[]) => results.map((r) => r.name);

/** The next snapshot that `wanted` accepts. */
function next<T>(live: LiveQuery<T>, wanted: (snapshot: Snapshot<T>) => boolean): Promise<Snapshot<T>> {
  return new Promise((resolve) => {
    let done = false;
    let stop: (() => void) | undefined;
    stop = live.subscribe((snapshot) => {
      if (done || !wanted(snapshot)) return;
      done = true;
      stop?.();
      resolve(snapshot);
    });
    if (done) stop();
  });
}

describe('a live query of the outputs of a flow', () => {
  /**
   * The verdict of the executor, from the store: an instance is a valid output while a receipt link
   * names it and its name is the name that the receipt committed to.
   */
  function flows() {
    const s = kitchen();
    const outputs = new Map<string, string>();
    const flowValidOutputs = async () => {
      const rows = await s.perspective.querySparql<Array<{ output: string; name: string }>>(
        `SELECT ?output ?name WHERE { ?output <ad4m://flow/receipt> ?r . ?output <read://name> ?name }`,
      );
      return rows
        .filter((row) => outputs.get(row.output) === row.name)
        .map((row) => ({ output: { id: row.output } }));
    };
    const mint = (id: string, committed: string) => {
      outputs.set(id, committed);
      s.link(id, 'ad4m://flow/receipt', '<ad4m://flow/receipt/1>');
      s.publish();
    };
    const rename = (id: string, name: string) => {
      s.remove((l) => l.s === id && l.p === 'read://name');
      s.link(id, 'read://name', `"${name}"`);
      s.publish();
    };
    return { ...s, perspective: Object.assign(s.perspective, { flowValidOutputs }), mint, rename };
  }

  it('follows a new receipt, an edit that makes an output not valid, and the edit back', async () => {
    const s = flows();
    const live = Recipe.query(s.perspective, { where: { producedByFlow: { flow: 'flow://f' } } });
    expect((await live.first).results).toEqual([]);
    const holds = (wanted: string[]) =>
      next(live, (snapshot) => JSON.stringify(names(snapshot.data?.results ?? [])) === JSON.stringify(wanted));

    s.mint('read://r/2', 'Soup');
    await holds(['Soup']);
    s.rename('read://r/2', 'Stew');
    await holds([]);
    s.rename('read://r/2', 'Soup');
    await holds(['Soup']);

    live.dispose();
    expect(s.watching()).toBe(0);
  });
});

describe('one read', () => {
  it('refuses `links` for a reverse relation, and for a key that names no field', async () => {
    const s = kitchen();
    await expect(Ingredient.findAll(s.perspective, { links: ['recipes'] })).rejects.toThrow(
      'ad4m query: the links of ReadIngredient.recipes, which is a reverse relation',
    );
    await expect(Recipe.findAll(s.perspective, { links: ['ratingg'] })).rejects.toThrow(
      'ad4m query: the links of ReadRecipe.ratingg, which is not a field',
    );
  });

  it('findAll gives an instance of the class for each match, oldest first', async () => {
    const s = kitchen();
    const results = await Recipe.findAll(s.perspective);
    expect(results.every((r) => r instanceof Recipe)).toBe(true);
    expect(names(results)).toEqual(['Pasta', 'Soup', 'Bread', 'Salad']);
    expect(results[0]).toMatchObject({ id: 'read://r/1', rating: 5, author: AGENT, createdAt: at(1) });
    expect(results[0].isDirty()).toBe(false);
  });

  it.each([
    [{ name: 'Pasta' }, ['Pasta']],
    [{ rating: { gt: 3 } }, ['Pasta', 'Bread']],
    [{ rating: { between: [3, 4] } }, ['Soup', 'Bread']],
    [{ rating: [2, 5] }, ['Pasta', 'Salad']],
    [{ name: { not: 'Pasta' } }, ['Soup', 'Bread', 'Salad']],
    [{ name: { contains: 'a' } }, ['Pasta', 'Bread', 'Salad']],
    [{ timestamp: { gt: at(2) } }, ['Bread', 'Salad']],
    [{ createdAt: { between: [at(2), at(3)] } }, ['Soup', 'Bread']],
    [{ author: OTHER }, ['Salad']],
    [{ OR: [{ name: 'Soup' }, { rating: 5 }] }, ['Pasta', 'Soup']],
    [{ NOT: { rating: { lt: 4 } } }, ['Pasta', 'Bread']],
  ] as Array<[any, string[]]>)('findAll and count apply the where %j', async (where, expected) => {
    const s = kitchen();
    expect(names(await Recipe.findAll(s.perspective, { where }))).toEqual(expected);
    expect(await Recipe.count(s.perspective, { where })).toBe(expected.length);
  });

  it('reads one instance by its id with one query for the id and one for its values', async () => {
    const s = kitchen();
    const soup = new Recipe(s.perspective, 'read://r/2');
    await soup.get();
    expect(soup).toMatchObject({ name: 'Soup', rating: 3, ingredients: [] });
    expect(s.queries).toHaveLength(2);
  });

  it('asks for a total only when the caller reads it', async () => {
    const s = kitchen();
    await Recipe.findAll(s.perspective, { limit: 1 });
    expect(s.queries.some((q) => q.includes('COUNT(DISTINCT'))).toBe(false);
    const { results, totalCount } = await Recipe.findAllAndCount(s.perspective, { limit: 1 });
    expect(names(results)).toEqual(['Pasta']);
    expect(totalCount).toBe(4);
  });

  it('paginate reads by offset and gives the total', async () => {
    const s = kitchen();
    const page = await Recipe.paginate(s.perspective, 3, 2, { after: 'ignored' } as any);
    expect(page).toMatchObject({ pageSize: 3, pageNumber: 2, totalCount: 4 });
    expect(names(page.results)).toEqual(['Salad']);
  });

  it('page reads by cursor, keeps the query and gives no total', async () => {
    const s = kitchen();
    const query = { order: { createdAt: 'DESC' as const }, where: { rating: { gt: 2 } } };
    const first = await Recipe.page(s.perspective, 2, '', query);
    expect(names(first.results)).toEqual(['Bread', 'Soup']);
    expect(first).not.toHaveProperty('totalCount');
    const second = await Recipe.page(s.perspective, 2, first.nextCursor, { ...query, offset: 30 });
    expect(names(second.results)).toEqual(['Pasta']);
    expect(second.nextCursor).toBeUndefined();
  });

  it('page refuses a cursor from the other direction and a cursor that no page gave', async () => {
    const s = kitchen();
    const first = await Recipe.page(s.perspective, 2, '', { order: { createdAt: 'DESC' } });
    await expect(Recipe.page(s.perspective, 2, first.nextCursor, { order: { createdAt: 'ASC' } })).rejects.toThrow(
      'ad4m query: a cursor from a page in the other direction',
    );
    await expect(Recipe.page(s.perspective, 2, '["a"]', {})).rejects.toThrow('which no page gave');
  });

  it('page reads several classes by cursor', async () => {
    const s = kitchen();
    s.create(Step, 'read://step/boil', { text: 'boil' }, { time: 5 });
    const query = { order: { createdAt: 'DESC' as const }, limit: 3, after: '' };
    const first = await findBySparql<Ad4mModel>([Recipe, Step], s.perspective, query);
    const second = await findBySparql<Ad4mModel>([Recipe, Step], s.perspective, { ...query, after: first.nextCursor });
    expect([...first.results, ...second.results].map((r) => r.id)).toEqual(
      ['read://step/boil', 'read://r/4', 'read://r/3', 'read://r/2', 'read://r/1'],
    );
    expect(second.nextCursor).toBeUndefined();
  });

  it('count ignores a cursor', async () => {
    const s = kitchen();
    expect(await Recipe.count(s.perspective, { after: 'ignored' } as any)).toBe(4);
  });

  it('reads the newest with the shape that the ordered index answers', async () => {
    const s = kitchen();
    const results = await Recipe.findAll(s.perspective, { order: { createdAt: 'DESC' }, limit: 2 });
    expect(names(results)).toEqual(['Salad', 'Bread']);
    // The flag is a constant, and the member pattern has no FILTER, UNION or VALUES.
    const page = s.queries.find((q) => q.includes('ORDER BY DESC'))!;
    expect(page).toContain('<read://recipe>');
    expect(page).not.toMatch(/FILTER|UNION|VALUES/);
    expect(page).toContain('(MIN(?t) AS ?c)');
    expect(page).toContain('ORDER BY DESC(?c) ASC(?s)');
  });

  it('writes prefixed names, and adds no guard to the dataset rules', async () => {
    const s = kitchen();
    await Recipe.findAll(s.perspective, { order: { createdAt: 'DESC' }, limit: 2 });
    for (const query of s.queries) {
      const lines = query.split('\n');
      const body = lines.filter((line) => !line.startsWith('PREFIX')).join('\n');
      for (const namespace of Object.values(PREFIXES)) expect(body).not.toContain(`<${namespace}`);
      expect(query).not.toContain('proofValid');
    }
    expect(s.queries[0]).toContain('GRAPH derived:all');
  });

  it('keeps the requested properties and the id', async () => {
    const s = kitchen();
    const [first] = await Recipe.findAll(s.perspective, { properties: ['name'], limit: 1 });
    expect(first).toMatchObject({ id: 'read://r/1', name: 'Pasta' });
    expect(first.rating).toBeUndefined();
  });

  it('refuses what SPARQL cannot answer correctly, and does not read', async () => {
    const s = kitchen();
    await expect(Recipe.findAll(s.perspective, { includeUnverified: true } as any)).rejects.toThrow('includeUnverified');
    await expect(Recipe.findAll(s.perspective, { deepQuery: false } as any)).rejects.toThrow('deepQuery');
    expect(s.queries).toEqual([]);
  });
});

describe('the times of an instance', () => {
  @Model({ name: 'TimedMember' })
  class Member extends Ad4mModel {
    @Flag({ through: 'time://kind', value: 'time://member' })
    kind: string = '';
  }

  @Model({ name: 'TimedPost' })
  class Post extends Ad4mModel {
    @Flag({ through: 'time://kind', value: 'time://post' })
    kind: string = '';
    @Property({ through: 'time://title' })
    title: string = '';
    @HasMany(() => Member, { through: 'time://reply' })
    replies: string[] = [];
    @HasMany({ through: 'time://tag' })
    tags: string[] = [];
  }

  it('are those of its data, not of its relations to instances, in a result, a where and an order', async () => {
    const s = space();
    s.create(Member, 'time://m/1', {}, { time: 0 });
    s.create(Post, 'time://p/1', { title: 'one' }, { time: 1 });
    s.create(Post, 'time://p/2', { title: 'two' }, { time: 2 });
    s.link('time://p/1', 'time://tag', '<time://tags/a>', { time: 3 });
    // The latest link of the two posts, and by another agent.
    s.link('time://p/2', 'time://reply', '<time://m/1>', { time: 4, author: OTHER });

    const found = await Post.findAll(s.perspective, { order: { updatedAt: 'DESC' } });
    expect(found.map((p) => [p.title, p.updatedAt])).toEqual([
      ['one', at(3)],
      ['two', at(2)],
    ]);
    expect(found[1].replies).toEqual(['time://m/1']);
    expect(await Post.count(s.perspective, { where: { updatedAt: { gt: at(3) } } as any })).toBe(0);
    expect(await Post.count(s.perspective, { where: { author: OTHER } })).toBe(0);
  });
});

describe('includes and projections', () => {
  @Model({ name: 'ReadItem' })
  class Item extends Ad4mModel {
    @Property({ through: 'inc://name', required: true })
    name: string = '';
  }

  @Model({ name: 'ReadList' })
  class List extends Ad4mModel {
    @Property({ through: 'inc://title', required: true })
    title: string = '';
    @HasMany(() => Item, { through: 'inc://item' })
    items: Item[] = [];
    @HasOne(() => Item, { through: 'inc://pinned' })
    pinned?: Item;
    @HasMany({ through: 'inc://tag' })
    tags: string[] = [];
    @HasMany({ through: 'inc://attachment', polymorphic: true })
    attachments: string[] = [];
    @BelongsToOne(() => List, { through: 'inc://sublist' })
    owner?: string;
    @BelongsToMany(() => List, { through: 'inc://linked' })
    linkedFrom: string[] = [];
  }

  const lists = () => {
    const s = space();
    s.create(Item, 'inc://i/1', { name: 'milk' });
    s.create(Item, 'inc://i/2', { name: 'eggs' });
    s.create(List, 'inc://l/1', {
      title: 'groceries',
      items: ['inc://i/1', 'inc://i/2'],
      pinned: 'inc://i/2',
      tags: ['inc://t/a', 'inc://t/b'],
    });
    s.create(List, 'inc://l/0', { title: 'parent' });
    s.link('inc://l/0', 'inc://sublist', '<inc://l/1>');
    s.link('inc://l/0', 'inc://linked', '<inc://l/1>');
    return s;
  };
  const read = (s: ReturnType<typeof space>, query: object) =>
    List.findAll(s.perspective, { ...query, where: { title: 'groceries' } } as any).then((all) => all[0] as any);

  it('includeAll reads the forward relations and leaves the belongs-to ones as ids', async () => {
    const list = await read(lists(), { includeAll: true });
    expect(list.items.map((i: Item) => i.name)).toEqual(['milk', 'eggs']);
    expect(list.items[0]).toBeInstanceOf(Item);
    expect(list.items[0].isDirty()).toBe(false);
    expect(list.pinned).toBeInstanceOf(Item);
    expect(list.owner).toBe('inc://l/0');
    expect(list.linkedFrom).toEqual(['inc://l/0']);
  });

  it('includeAll keeps an explicit include entry', async () => {
    const list = await read(lists(), { includeAll: true, include: { items: { limit: 1 } } });
    expect(list.items.map((i: Item) => i.name)).toEqual(['milk']);
    expect(list.pinned.name).toBe('eggs');
  });

  it('includeAll applies to each class of a union', async () => {
    const [list] = await Ad4mModel.findAllOf(lists().perspective, [List, Item], {
      where: { title: 'groceries' },
      includeAll: true,
    });
    expect((list as any).items[0]).toBeInstanceOf(Item);
  });

  it('gives a count, the first record, a list and plain IRIs from `$` projections', async () => {
    const list = await read(lists(), {
      include: {
        $itemCount: { from: 'items', count: true },
        $newest: { from: 'items', order: { createdAt: 'DESC' }, limit: 1 },
        $eggs: { from: 'items', where: { name: 'eggs' } },
        $firstTag: { from: 'tags', limit: 1 },
      },
    });
    expect(list.$itemCount).toBe(2);
    expect(list.$newest).toMatchObject({ name: 'eggs' });
    expect(list.$eggs.map((i: Item) => i.name)).toEqual(['eggs']);
    expect(list.$firstTag).toBe('inc://t/a');
  });

  it('gives records from a projection over a `polymorphic` relation with no target class', async () => {
    const s = lists();
    s.link('inc://l/1', 'inc://attachment', '<inc://i/1>');
    const list = await read(s, { include: { $first: { from: 'attachments', limit: 1 } } });
    expect(list.$first).toMatchObject({ id: 'inc://i/1', name: 'milk' });
  });

  it('applies `limit` and `offset` to a `polymorphic` include', async () => {
    const s = lists();
    for (const member of ['inc://i/1', 'inc://i/2']) s.link('inc://l/1', 'inc://attachment', `<${member}>`);
    const list = await read(s, { include: { attachments: { limit: 1, offset: 1 } } });
    expect(list.attachments.map((i: Item) => i.id)).toEqual(['inc://i/2']);
  });

  it('reads a `$` projection inside a nested include, and leaves the caller\'s query as it was', async () => {
    const s = lists();
    s.create(List, 'inc://l/9', { title: 'top' });
    s.link('inc://l/9', 'inc://sublist', '<inc://l/1>');
    const query = {
      include: { owner: { include: { $itemCount: { from: 'items', count: true } } } },
    };
    const before = JSON.stringify(query);
    const list = await read(s, query as any);
    expect(list.owner.$itemCount).toBe(0);
    expect(JSON.stringify(query)).toBe(before);
  });
});

describe('the parent scope', () => {
  @Model({ name: 'ScopeComment' })
  class Comment extends Ad4mModel {
    @Property({ through: 'scope://body', required: true })
    body: string = '';
  }

  @Model({ name: 'ScopePost' })
  class Post extends Ad4mModel {
    @HasMany(() => Comment, { through: 'scope://has_comment' })
    comments: Comment[] = [];
    @HasOne(() => Comment, { through: 'scope://pinned_comment' })
    pinned?: Comment;
  }

  const walkOf = (parent: any) => lowerQuery([Comment], { parent }).walk;

  it('keeps the predicate as written', () => {
    expect(walkOf({ id: 'we://a', predicate: 'scope://has_comment' })).toEqual({
      ids: ['we://a'],
      edges: [{ predicate: 'scope://has_comment' }],
    });
  });

  it('takes the predicate from the class that declares the relation, or from `field`', () => {
    expect(walkOf({ ids: 'we://a', model: Post })!.edges).toEqual([{ predicate: 'scope://has_comment' }]);
    expect(walkOf({ ids: 'we://a', model: Post, field: 'pinned' })!.edges).toEqual([
      { predicate: 'scope://pinned_comment' },
    ]);
  });

  it('passes the options of a traversal', () => {
    expect(
      walkOf({ ids: ['we://a'], model: Post, transitive: true, direction: 'in', maxDepth: 3 }),
    ).toMatchObject({ ids: ['we://a'], inbound: true, transitive: true, maxDepth: 3, levels: undefined });
    expect(walkOf({ ids: 'we://a', model: Post, limitPerAnchor: 5 })!.limitPerAnchor).toBe(5);
    expect(walkOf({ ids: 'we://a', model: Post, levels: [10, 5] })!.levels).toEqual([10, 5]);
  });

  it('reads the children of one parent', async () => {
    const s = space();
    s.create(Comment, 'scope://c/1', { body: 'in' });
    s.create(Comment, 'scope://c/2', { body: 'out' });
    s.create(Post, 'scope://p/1', { comments: ['scope://c/1'] });
    const found = await Comment.findAll(s.perspective, { parent: { id: 'scope://p/1', model: Post } });
    expect(found.map((c) => c.body)).toEqual(['in']);
  });

  @Model({ name: 'ScopeSection' })
  class Section extends Ad4mModel {
    @Property({ through: 'scope://rank', required: true })
    rank: number = 0;
    @HasMany({ through: 'scope://has_section' })
    sections: string[] = [];
  }

  /** `root` holds `a` and `b`. `a` holds `a1`, and `a1` holds `root` again. */
  function sections() {
    const s = space();
    s.create(Section, 'scope://s/a1', { rank: 3, sections: ['scope://s/root'] });
    s.create(Section, 'scope://s/a', { rank: 1, sections: ['scope://s/a1'] });
    s.create(Section, 'scope://s/b', { rank: 2 });
    s.create(Section, 'scope://s/root', { rank: 0, sections: ['scope://s/a', 'scope://s/b'] });
    return s;
  }

  const under = async (s: ReturnType<typeof space>, parent: Record<string, unknown>) => {
    const found = await Section.findAll(s.perspective, {
      parent: { predicate: 'scope://has_section', ...parent } as any,
      order: { rank: 'ASC' },
    });
    return found.map((section) => section.id);
  };

  it('gives an anchor that is also a child of an anchor to a bound for each anchor', async () => {
    const found = await under(sections(), { ids: ['scope://s/root', 'scope://s/a'], limitPerAnchor: 1 });
    expect(found).toEqual(['scope://s/a', 'scope://s/a1']);
  });

  it('applies `where` before the bound of each anchor', async () => {
    const found = await Section.findAll(sections().perspective, {
      parent: { ids: ['scope://s/root'], predicate: 'scope://has_section', limitPerAnchor: 1 },
      where: { rank: { gt: 1 } },
      order: { rank: 'ASC' },
    });
    expect(found.map((section) => section.id)).toEqual(['scope://s/b']);
  });

  it('never gives an anchor of a walk by levels, also when a cycle reaches it', async () => {
    const s = sections();
    expect(await under(s, { ids: ['scope://s/root'], levels: [5, 5, 5] })).toEqual([
      'scope://s/a',
      'scope://s/b',
      'scope://s/a1',
    ]);
    expect(await under(s, { ids: ['scope://s/root', 'scope://s/a'], levels: [5] })).toEqual([
      'scope://s/b',
      'scope://s/a1',
    ]);
  });

  it.each([
    ['`levels` with `transitive`', { levels: [1], transitive: true }],
    ['`levels` with `limitPerAnchor`', { levels: [1], limitPerAnchor: 1 }],
    ['`limitPerAnchor` with `transitive`', { limitPerAnchor: 1, transitive: true }],
    ['`maxDepth` without `transitive`', { maxDepth: 2 }],
  ])('refuses %s', async (reason, options) => {
    await expect(under(sections(), { ids: ['scope://s/root'], ...options })).rejects.toThrow(
      `ad4m query: ${reason}`,
    );
  });
});

describe('the link status', () => {
  const status = (linkStatus: any) => lowerQuery([Recipe], { linkStatus }).linkStatus;

  it('reads both statuses unless the caller names one', () => {
    expect(status(undefined)).toBeUndefined();
    expect(status(null)).toBeUndefined();
    expect(status('Shared')).toBe('shared');
  });

  it('reads only the links of the status', async () => {
    const s = kitchen();
    s.create(Recipe, 'read://r/5', { name: 'Draft', rating: 1 }, { status: 'Local', time: 5 });
    expect(names(await Recipe.findAll(s.perspective, { linkStatus: 'local' }))).toEqual(['Draft']);
  });

  it('gives each `__links` row the proof, its anchor and the person of the signing key', async () => {
    const s = kitchen();
    s.create(Recipe, 'read://r/6', {}, { time: 6 });
    s.link('read://r/6', 'read://note', '"signed"', { time: 7, anchor: 42, person: 'did:test:person' });
    const [found] = (await Recipe.findAll(s.perspective, {
      where: { id: 'read://r/6' },
      links: ['read://note'],
    })) as any[];
    expect(found.__links['read://note']).toEqual([
      {
        author: AGENT,
        timestamp: '2026-01-01T00:00:07Z',
        data: { source: 'read://r/6', predicate: 'read://note', target: 'literal:string:signed' },
        proof: {
          key: `${AGENT}#key`,
          signature: expect.stringContaining('signature-'),
          valid: true,
          invalid: false,
          anchor: 42,
        },
        person: 'did:test:person',
        status: 'SHARED',
      },
    ]);
  });

  it('fills a local property from Local links only, and never in a shared read', async () => {
    @Model({ name: 'ReadDevice' })
    class Device extends Ad4mModel {
      @Flag({ through: 'dev://kind', value: 'dev://device' })
      kind: string = '';
      @Property({ through: 'dev://pin', local: true })
      pin: string = '';
    }
    const s = space();
    s.create(Device, 'dev://d/1', {}, { time: 1 });
    s.link('dev://d/1', 'dev://pin', '"mine"', { time: 2, status: 'Local' });
    // A later link of a peer for the same predicate.
    s.link('dev://d/1', 'dev://pin', '"theirs"', { time: 3, author: OTHER });

    expect((await Device.findAll(s.perspective))[0].pin).toBe('mine');
    expect(await Device.count(s.perspective, { where: { pin: 'mine' } })).toBe(1);
    expect(await Device.count(s.perspective, { where: { pin: 'theirs' } })).toBe(0);
    expect((await Device.findAll(s.perspective, { linkStatus: 'shared' }))[0].pin).toBeFalsy();
    expect(await Device.count(s.perspective, { linkStatus: 'shared', where: { pin: 'mine' } })).toBe(0);

    // The `__links` rows obey the same rule, by the name of the field and by its predicate.
    for (const links of ['pin', 'dev://pin']) {
      const rows = (await Device.findAll(s.perspective, { links: [links] }))[0] as any;
      expect(rows.__links[links].map((l: any) => [l.data.target, l.status])).toEqual([
        ['literal:string:mine', 'LOCAL'],
      ]);
      const shared = (await Device.findAll(s.perspective, { linkStatus: 'shared', links: [links] }))[0] as any;
      expect(shared.__links[links]).toEqual([]);
    }
  });
});

describe('one read over several classes', () => {
  @Model({ name: 'UnionTask' })
  class Task extends Ad4mModel {
    @Flag({ through: 'u://kind', value: 'u://task' })
    kind: string = '';
    @Property({ through: 'u://status' })
    status: string = '';
  }

  @Model({ name: 'UnionNote' })
  class Note extends Ad4mModel {
    @Flag({ through: 'u://kind', value: 'u://note' })
    kind: string = '';
    @Property({ through: 'u://body' })
    body: string = '';
  }

  const both = () => {
    const s = space();
    s.create(Task, 'u://t1', { status: 'open' });
    s.create(Note, 'u://n1', { body: 'hi' });
    return s;
  };

  it('builds each row as its own class', async () => {
    const [task, note] = await Ad4mModel.findAllOf(both().perspective, [Task, Note]);
    expect(task).toBeInstanceOf(Task);
    expect((task as Task).status).toBe('open');
    expect(note).toBeInstanceOf(Note);
    expect((note as Note).body).toBe('hi');
  });

  it('refuses a parent scope that the classes resolve differently', () => {
    @Model({ name: 'UnionBoard' })
    class Board extends Ad4mModel {
      @HasMany(() => Task, { through: 'u://tasks' })
      tasks: string[] = [];
      @HasMany(() => Note, { through: 'u://notes' })
      notes: string[] = [];
    }
    expect(lowerQuery([Task, Note], { parent: { id: 'u://c', predicate: 'u://item' } }).walk!.edges).toEqual([
      { predicate: 'u://item' },
    ]);
    expect(() => lowerQuery([Task, Note], { parent: { id: 'u://b', model: Board } })).toThrow(/different predicates/);
  });

  it('keeps an instance of each class up to date, and save() updates a pushed instance', async () => {
    const s = both();
    const mutate = jest.fn(async () => ({ ids: [] }));
    const perspective = Object.assign(s.perspective, { mutate });
    const live = Ad4mModel.queryOf(perspective, [Task, Note]);
    await live.first;
    s.create(Note, 'u://n2', { body: 'later' });
    s.publish();
    const { data } = await next(live, (snapshot) => snapshot.data?.results.length === 3);
    const note = data!.results[2] as Note;
    expect(note).toBeInstanceOf(Note);
    expect(note.isDirty()).toBe(false);
    note.body = 'changed';
    jest.spyOn(note as any, 'getData').mockResolvedValue(note);
    await note.save();
    expect(mutate).toHaveBeenCalledWith(
      [{ op: 'update', class: Note.queriedAs(), id: 'u://n2', set: { body: 'changed' } }],
      {},
    );
    live.dispose();
  });
});

describe('the parts of a query over classes that differ', () => {
  @Model({ name: 'MixAuthor' })
  class Author extends Ad4mModel {
    @Property({ through: 'mix://name', required: true })
    name: string = '';
  }

  @Model({ name: 'MixTag' })
  class Tag extends Ad4mModel {
    @Property({ through: 'mix://label', required: true })
    label: string = '';
  }

  @Model({ name: 'MixCard' })
  class Card extends Ad4mModel {
    @Flag({ through: 'mix://kind', value: 'mix://card' })
    kind: string = 'mix://card';
    @HasOne(() => Author, { through: 'mix://by' })
    by?: Author;
    @HasMany(() => Author, { through: 'mix://mark' })
    marks: Author[] = [];
  }

  @Model({ name: 'MixRoute' })
  class Route extends Ad4mModel {
    @Flag({ through: 'mix://kind', value: 'mix://route' })
    kind: string = 'mix://route';
    @HasMany(() => Tag, { through: 'mix://mark' })
    marks: Tag[] = [];
  }

  /** Canvas `a` holds a card, then a route, then a card. Canvas `b` holds a route. */
  function canvases() {
    const s = space();
    s.create(Author, 'mix://author/z', { name: 'zed' });
    s.create(Author, 'mix://author/a', { name: 'amy' });
    s.create(Tag, 'mix://tag/1', { label: 'red' });
    s.create(Card, 'mix://card/1', { by: 'mix://author/z', marks: ['mix://author/a'] });
    s.create(Route, 'mix://route/1', { marks: ['mix://tag/1'] });
    s.create(Card, 'mix://card/2', { by: 'mix://author/a' });
    s.create(Route, 'mix://route/2', {});
    for (const item of ['mix://card/1', 'mix://route/1', 'mix://card/2']) {
      s.link('mix://canvas/a', 'mix://item', `<${item}>`);
    }
    s.link('mix://canvas/b', 'mix://item', '<mix://route/2>');
    return s;
  }

  const read = async (query: object) =>
    (await Ad4mModel.findAllOf(canvases().perspective, [Card, Route], query as any)) as any[];
  const anchors = { ids: ['mix://canvas/a', 'mix://canvas/b'], predicate: 'mix://item' };

  it('keeps one number of rows for each anchor, over all the classes together', async () => {
    const limited = await read({ parent: { ...anchors, limitPerAnchor: 2 } });
    expect(limited.map((r) => r.id)).toEqual(['mix://card/1', 'mix://route/1', 'mix://route/2']);
    const levels = await read({ parent: { ...anchors, levels: [2] } });
    expect(levels.map((r) => r.id)).toEqual(['mix://card/1', 'mix://route/1', 'mix://route/2']);
  });

  it('sorts a class that does not have the relation of a dotted key last', async () => {
    for (const [dir, cards] of [
      ['ASC', ['mix://card/2', 'mix://card/1']],
      ['DESC', ['mix://card/1', 'mix://card/2']],
    ] as const) {
      const found = await read({ order: { 'by.name': dir } });
      expect(found.map((r) => r.id)).toEqual([...cards, 'mix://route/1', 'mix://route/2']);
    }
  });

  it('matches no instance of a class that does not have the field of an author test', async () => {
    const found = await read({ where: { by: { author: AGENT } } });
    expect(found.map((r) => r.id)).toEqual(['mix://card/1', 'mix://card/2']);
  });

  it('reads a `$` projection over relations with different target classes for each class', async () => {
    const found = await read({ include: { $mark: { from: 'marks', limit: 1 } } });
    const marks = Object.fromEntries(found.map((r) => [r.id, r.$mark]));
    // A `$` projection gives the data of each record, with the fields of its own class.
    expect(marks['mix://card/1']).toMatchObject({ id: 'mix://author/a', name: 'amy' });
    expect(marks['mix://route/1']).toMatchObject({ id: 'mix://tag/1', label: 'red' });
  });
});

describe('a live read', () => {
  it('gives the first page as the initial snapshot, and then each change', async () => {
    const s = kitchen();
    const live = Recipe.query(s.perspective, { limit: 2, offset: 1, count: true });
    const seen: Snapshot<Page<Recipe>>[] = [];
    live.subscribe((snapshot) => seen.push(snapshot));
    expect(seen).toHaveLength(0);
    const first = await live.first;
    expect(names(first.results)).toEqual(['Soup', 'Bread']);
    expect(first.totalCount).toBe(4);
    expect(seen).toHaveLength(1);
    expect(seen[0]).toMatchObject({ status: 'ready', initial: true });

    // A new recipe past the page leaves the rows and moves the count.
    s.create(Recipe, 'read://r/5', { name: 'Stew' });
    s.publish();
    const changed = await next(live, (snapshot) => snapshot.data?.totalCount === 5);
    expect(changed.initial).toBe(false);
    expect(names(changed.data!.results)).toEqual(['Soup', 'Bread']);
    live.dispose();
    expect(s.watching()).toBe(0);
  });

  it('emits nothing when a query opens again with the same answer', async () => {
    const s = kitchen();
    const live = Recipe.query(s.perspective);
    await live.first;
    const seen: Page<Recipe>[] = [];
    live.subscribe((snapshot) => seen.push(snapshot.data!));
    seen.length = 0;

    s.publish({ reopened: true });
    // A sentinel on the same channel: the change after it is the next emission.
    s.create(Recipe, 'read://r/5', { name: 'Stew' });
    s.publish();
    await next(live, (snapshot) => snapshot.data?.results.length === 5);
    expect(seen.map((page) => page.results.length)).toEqual([5]);
    live.dispose();
  });

  it('ends on the latest state after changes that arrive during a read', async () => {
    const s = kitchen();
    const live = Recipe.query(s.perspective);
    await live.first;
    for (const n of [5, 6, 7]) {
      s.create(Recipe, `read://r/${n}`, { name: `n${n}` });
      s.publish();
    }
    const last = await next(live, (snapshot) => snapshot.data?.results.length === 7);
    expect(last.data!.results[6].name).toBe('n7');
    live.dispose();
  });

  it('does not stop when a listener throws', async () => {
    const log = jest.spyOn(console, 'error').mockImplementation(() => {});
    const s = kitchen();
    const live = Recipe.query(s.perspective);
    const counts: number[] = [];
    live.subscribe((snapshot) => {
      counts.push(snapshot.data!.results.length);
      throw new Error('consumer failed');
    });
    await live.first;
    s.create(Recipe, 'read://r/5', { name: 'Stew' });
    s.publish();
    await next(live, (snapshot) => snapshot.data?.results.length === 5);
    expect(counts).toEqual([4, 5]);
    expect(live.getSnapshot().reopening).toBe(false);
    expect(log).toHaveBeenCalled();
    live.dispose();
    log.mockRestore();
  });

  it('delivers nothing after dispose', async () => {
    const s = kitchen();
    const live = Recipe.query(s.perspective);
    await live.first;
    const listener = jest.fn();
    live.subscribe(listener);
    listener.mockClear();
    live.dispose();
    live.dispose();
    s.create(Recipe, 'read://r/5', { name: 'Stew' });
    s.publish();
    expect(s.watching()).toBe(0);
    expect(listener).not.toHaveBeenCalled();
  });

  it('rejects `first` and releases its queries when disposed before the first value', async () => {
    const s = kitchen();
    const live = Recipe.query(s.perspective);
    live.dispose();
    await expect(live.first).rejects.toThrow('disposed');
    expect(s.watching()).toBe(0);
  });

  it('rejects `first` when the open fails, and releases its queries', async () => {
    const s = kitchen();
    const open = s.perspective.liveSparql;
    s.perspective.liveSparql = ((query: string) => {
      const live = open(query);
      const first = Promise.reject(new Error('boom'));
      first.catch(() => {});
      return { ...live, first };
    }) as any;
    const live = Recipe.query(s.perspective);
    await expect(live.first).rejects.toThrow('boom');
    expect(live.getSnapshot()).toMatchObject({ status: 'error' });
    expect(s.watching()).toBe(0);
  });

  it('drops a cursor from the query', async () => {
    const s = kitchen();
    const live = Recipe.query(s.perspective, { limit: 2, after: 'ignored' } as any);
    expect(names((await live.first).results)).toEqual(['Pasta', 'Soup']);
    live.dispose();
  });

  it('reads by class name what it reads by class', async () => {
    const s = kitchen();
    const query = { where: { name: 'Soup' }, limit: 5 };
    const byClass = Recipe.query(s.perspective, query);
    const byName = Ad4mModel.query(s.perspective, query as any, { className: 'ReadRecipe' });
    const plain = (page: Page<any>) => page.results.map((r) => ({ id: r.id, name: r.name, class: r.constructor.name }));
    expect(plain(await byName.first)).toEqual(plain(await byClass.first));
    byClass.dispose();
    byName.dispose();
    expect(() => Ad4mModel.query(s.perspective, {}, { className: 'NoSuchClass' })).toThrow('NoSuchClass');
  });
});

describe('the read hooks of an app', () => {
  @Model({ name: 'HookedNote' })
  class Note extends Ad4mModel {
    @Flag({ through: 'hook://kind', value: 'hook://note' })
    kind: string = '';
    @Property({ through: 'ad4m://stored' })
    title: string = '';
  }

  /** The app writes `app://…` for a predicate that ADAM stores as `ad4m://…`. */
  @Model({ name: 'HookedPage' })
  class Page_ extends Ad4mModel {
    @Flag({ through: 'hook://kind', value: 'hook://page' })
    kind: string = '';
    @Property({ through: 'app://stored' })
    title: string = '';
  }

  const seen: unknown[][] = [];
  beforeAll(() => {
    Page_.readHooks = {
      catalog: createCatalog({ predicate: (p) => p.replace(/^app:/, 'ad4m:') }),
      parent: (parent) => {
        const named = parent as { id: string; relation?: string };
        return { id: named.id, predicate: `hook://${named.relation}` };
      },
      instances: (instances) => {
        seen.push(instances);
        for (const instance of instances as any[]) instance.named = 'Page';
      },
    };
  });

  function shelf() {
    const s = space();
    s.create(Note, 'hook://n/1', { title: 'a note' });
    for (const [id, title] of [
      ['hook://p/1', 'first'],
      ['hook://p/2', 'second'],
    ]) {
      s.type(Page_, id);
      s.link(id, 'hook://kind', '<hook://page>');
      s.link(id, 'ad4m://stored', `"${title}"`);
    }
    s.link('hook://shelf', 'hook://holds', '<hook://p/2>');
    return s;
  }

  it('uses the catalog, the parent and the instances hook in a one-time read, a live read and get()', async () => {
    const { perspective } = shelf();
    const parent = { id: 'hook://shelf', relation: 'holds' } as any;

    const found: any[] = await Page_.findAll(perspective, { parent });
    expect(found.map((p) => [p.title, p.named])).toEqual([['second', 'Page']]);
    expect(await Page_.count(perspective, { parent } as any)).toBe(1);

    const live = Page_.query(perspective, { parent });
    const first: any = await live.first;
    expect(first.results.map((p: any) => [p.title, p.named])).toEqual([['second', 'Page']]);
    live.dispose();

    seen.length = 0;
    const one = new Page_(perspective, 'hook://p/1');
    await one.get();
    expect(one.title).toBe('first');
    expect(seen).toHaveLength(1);
  });

  it('reads through a stand-in of a class, as an app that resolves its classes late does', async () => {
    const { perspective } = shelf();
    const standIn = new Proxy(function standIn() {} as unknown as typeof Note, {
      get: (_target, property, receiver) => Reflect.get(Note, property, receiver),
    });
    const found = await standIn.findAll(perspective);
    expect(found.map((n) => n.title)).toEqual(['a note']);
    expect(found[0]).toBeInstanceOf(Note);
    const live = standIn.query(perspective);
    expect((await live.first).results.map((n: any) => n.title)).toEqual(['a note']);
    live.dispose();
  });

  it('does not change the reads of another class', async () => {
    const { perspective } = shelf();
    seen.length = 0;
    const notes: any[] = await Note.findAll(perspective);
    expect(notes.map((n) => [n.title, n.named])).toEqual([['a note', undefined]]);
    expect(seen).toHaveLength(0);
  });
});
