/**
 * The values that `Ad4mModel` reads give for a field that a language holds, or that has a transform,
 * against a SPARQL store with the layout of ADAM (`../query/testSpace`).
 */
import { space } from '../query/testSpace';
import { concat, fileToDataUri, focus, literal, path } from '../shacl';
import { Ad4mModel } from './Ad4mModel';
import { Flag, HasOne, Model, Property } from './decorators';

@Model({ name: 'ValueAuthor' })
class Author extends Ad4mModel {
  @Flag({ through: 'value://kind', value: 'value://author' })
  kind: string = '';
  @Property({ through: 'value://name', resolveLanguage: 'literal' })
  name: string = '';
}

@Model({ name: 'ValueEntry' })
class Entry extends Ad4mModel {
  @Flag({ through: 'value://kind', value: 'value://entry' })
  kind: string = '';
  /** Each value is stored as a signed envelope, or as plain text from another writer. */
  @Property({ through: 'value://title', resolveLanguage: 'literal' })
  title: string = '';
  @Property({ through: 'value://rank', resolveLanguage: 'literal' })
  rank: number = 0;
  @Property({ through: 'value://picture', resolveLanguage: 'QmFiles' })
  picture: string = '';
  @Property({ through: 'value://caption', resolveLanguage: 'QmFiles', transform: concat(path('file://name'), literal('!')) })
  caption: string = '';
  @Property({ through: 'value://data', resolveLanguage: 'literal', transform: concat(literal('data:,'), focus()) })
  data: string = '';
  @Property({ through: 'value://tag', transform: concat(literal('#'), focus()) })
  tag: string = '';
  @Property({ through: 'value://avatar', resolveLanguage: 'QmFiles', transform: fileToDataUri })
  avatar: string = '';
  @HasOne(() => Author, { through: 'value://by' })
  by?: Author;
}

const signed = (data: unknown) => ({ author: 'did:test:signer', timestamp: '2026-01-01T00:00:00Z', data, proof: {} });

/** Three entries with signed titles and ranks. The third holds its title as plain text. */
function entries() {
  const s = space();
  const asked: string[] = [];
  const files: Record<string, unknown> = {
    'QmFiles://cat': { name: 'cat', data_base64: 'Y2F0', file_type: 'image/gif' },
    'QmFiles://dog': { name: 'dog', data_base64: 'ZG9n' },
  };
  s.perspective.getExpression = (async (address: string) => {
    asked.push(address);
    return address in files ? { data: JSON.stringify(files[address]) } : null;
  }) as typeof s.perspective.getExpression;
  s.create(Author, 'value://a/zoe', { name: signed('Zoe') }, { time: 1 });
  s.create(Author, 'value://a/ada', { name: signed('Ada') }, { time: 2 });
  s.create(Entry, 'value://e/1', { title: signed('Beta'), rank: signed(10), by: 'value://a/zoe' }, { time: 3 });
  s.create(Entry, 'value://e/2', { title: signed('Alpha'), rank: signed(9), by: 'value://a/ada' }, { time: 4 });
  s.create(Entry, 'value://e/3', { title: 'Gamma' }, { time: 5 });
  return { ...s, asked };
}

const ids = (found: Entry[]) => found.map((entry) => entry.id.replace('value://e/', ''));

describe('a comparison and a sort on a field with a `resolveLanguage`', () => {
  it.each([
    [{ title: 'Beta' }, ['1']],
    [{ title: 'Gamma' }, ['3']],
    [{ title: { not: 'Beta' } }, ['2', '3']],
    [{ title: ['Alpha', 'Gamma'] }, ['2', '3']],
    [{ title: { contains: 'a' } }, ['1', '2', '3']],
    // The envelope names its signer, which is not part of the value.
    [{ title: { contains: 'signer' } }, []],
    [{ rank: 9 }, ['2']],
    [{ rank: { gt: 9 } }, ['1']],
    [{ rank: { lte: 9 } }, ['2']],
    [{ title: { between: ['Alpha', 'Beta'] } }, ['1', '2']],
    [{ title: { lt: 'Beta' } }, ['2']],
    [{ by: { some: { name: 'Ada' } } }, ['2']],
  ] as Array<[any, string[]]>)('%j', async (where, expected) => {
    expect(ids(await Entry.findAll(entries().perspective, { where }))).toEqual(expected);
  });

  it('sorts by the data, with numbers as numbers', async () => {
    const { perspective } = entries();
    expect(ids(await Entry.findAll(perspective, { order: { title: 'ASC' } }))).toEqual(['2', '1', '3']);
    // 9 comes before 10, as a number. As text it comes after.
    expect(ids(await Entry.findAll(perspective, { order: { rank: 'ASC' } }))).toEqual(['2', '1', '3']);
    expect(ids(await Entry.findAll(perspective, { order: { rank: 'DESC' } }))).toEqual(['1', '2', '3']);
    expect(ids(await Entry.findAll(perspective, { order: { 'by.name': 'ASC' } }))).toEqual(['2', '1', '3']);
  });

  it('counts the instances that match', async () => {
    expect(await Entry.count(entries().perspective, { where: { rank: { gte: 9 } } })).toBe(2);
  });
});

describe('the value of a field with a language or a transform', () => {
  async function one(fields: Record<string, unknown>) {
    const s = entries();
    s.create(Entry, 'value://e/9', fields, { time: 9 });
    const found = (await Entry.findOne(s.perspective, { where: { id: 'value://e/9' } }))!;
    return { found, asked: s.asked };
  }

  it('gives file data as a data URI, with no transform and with `fileToDataUri`', async () => {
    const { found } = await one({ picture: 'QmFiles://cat', avatar: 'QmFiles://dog' });
    expect(found.picture).toBe('data:image/gif;base64,Y2F0');
    expect(found.avatar).toBe('data:image/png;base64,ZG9n');
  });

  it('applies a transform to the content, to the signed data and to a stored value', async () => {
    const { found, asked } = await one({ caption: 'QmFiles://cat', data: signed('abc123'), tag: 'news' });
    expect(found.caption).toBe('cat!');
    expect(found.data).toBe('data:,abc123');
    expect(found.tag).toBe('#news');
    expect(asked).toEqual(['QmFiles://cat']);
  });

  it('asks no language for text that is not an address', async () => {
    const { found, asked } = await one({ title: 'two words', picture: 'not an address', avatar: signed('plain') });
    expect([found.title, found.picture, found.avatar]).toEqual(['two words', 'not an address', 'plain']);
    expect(asked).toEqual([]);
  });

  it('keeps an address that no language answers', async () => {
    const { found } = await one({ picture: 'QmFiles://missing' });
    expect(found.picture).toBe('QmFiles://missing');
  });
});
