import { PerspectiveProxy } from './PerspectiveProxy';
import { SHACLShape } from '../shacl/SHACLShape';
import { SHACLFlow } from '../shacl/SHACLFlow';

function createProxy(client: any): PerspectiveProxy {
  return new PerspectiveProxy(
    {
      uuid: 'test-uuid',
      name: 'test',
      owners: [],
      sharedUrl: null,
      neighbourhood: null,
      state: 'Synced',
    } as any,
    client,
  );
}

function noteShape(): SHACLShape {
  const shape = new SHACLShape('app://Note');
  shape.addProperty({ name: 'title', path: 'app://title', datatype: 'http://www.w3.org/2001/XMLSchema#string', writable: true });
  shape.setConstructorActions([{ action: 'addLink', source: 'this', predicate: 'app://kind', target: 'app://note' }]);
  return shape;
}

describe('PerspectiveProxy shape registration', () => {
  it('registerShapes sends each shape as its JSON and answers what the executor did', async () => {
    const result = { unchanged: [], written: ['test://Note'], generation: 3 };
    const client = { registerShapes: jest.fn().mockResolvedValue(result) };
    const shape = noteShape();

    const answer = await createProxy(client).registerShapes([shape]);

    expect(client.registerShapes).toHaveBeenCalledWith('test-uuid', [shape.toJSON()]);
    expect(answer).toEqual(result);
  });

  it('shapes reads the named classes back as SHACLShape instances with their hashes', async () => {
    const stored = noteShape();
    const client = {
      shapes: jest.fn().mockResolvedValue([{ name: 'Note', shape: stored.toJSON(), hash: 'ab12' }]),
    };

    const [note, ...rest] = await createProxy(client).shapes(['Note']);

    expect(client.shapes).toHaveBeenCalledWith('test-uuid', ['Note'], undefined);
    expect(rest).toEqual([]);
    expect(note.name).toBe('Note');
    expect(note.hash).toBe('ab12');
    expect(note.shape).toBeInstanceOf(SHACLShape);
    expect(note.shape.toJSON()).toEqual(stored.toJSON());
  });

  it('shapes without names asks for every class', async () => {
    const client = { shapes: jest.fn().mockResolvedValue([]) };

    expect(await createProxy(client).shapes()).toEqual([]);
    expect(client.shapes).toHaveBeenCalledWith('test-uuid', undefined, undefined);
  });
});

describe('PerspectiveProxy.shapes with links', () => {
  const wireLink = (source: string, predicate: string, target: string) => ({
    author: 'did:test:a',
    timestamp: '2026-01-01T00:00:00.000Z',
    data: { source, predicate, target },
    proof: { key: 'k', signature: 's', valid: true },
    status: null,
  });

  it('asks for the links and answers them as LinkExpressions', async () => {
    const stored = noteShape();
    const client = {
      shapes: jest.fn().mockResolvedValue([{
        name: 'Note',
        shape: stored.toJSON(),
        hash: 'ab12',
        links: [wireLink('app://NoteShape', 'app://label', 'literal://string:Notes')],
      }]),
    };

    const [note] = await createProxy(client).shapes(['Note'], { links: true });

    expect(client.shapes).toHaveBeenCalledWith('test-uuid', ['Note'], true);
    expect(note.links?.map(l => [l.author, l.data.source, l.data.predicate, l.data.target])).toEqual([
      ['did:test:a', 'app://NoteShape', 'app://label', 'literal://string:Notes'],
    ]);
  });

  it('answers no links key when none were asked for', async () => {
    const client = {
      shapes: jest.fn().mockResolvedValue([{ name: 'Note', shape: noteShape().toJSON(), hash: 'ab12' }]),
    };

    const [note] = await createProxy(client).shapes(['Note']);

    expect('links' in note).toBe(false);
  });
});

describe('PerspectiveProxy.flows and getFlow', () => {
  const todo = () => {
    const flow = new SHACLFlow('Todo', 'todo://');
    flow.addState({ name: 'ready', value: 0 });
    flow.addState({ name: 'done', value: 1 });
    flow.addTransition({ actionName: 'Complete', fromState: 'ready', toState: 'done', actions: [] });
    return flow;
  };

  it('flows makes one call and answers SHACLFlow instances', async () => {
    const client = { flows: jest.fn().mockResolvedValue([{ name: 'Todo', flow: todo().toJSON() }]) };

    const [found, ...rest] = await createProxy(client).flows(['Todo']);

    expect(client.flows).toHaveBeenCalledTimes(1);
    expect(client.flows).toHaveBeenCalledWith('test-uuid', ['Todo']);
    expect(rest).toEqual([]);
    expect(found.name).toBe('Todo');
    expect(found.flow).toBeInstanceOf(SHACLFlow);
    expect(found.flow.toJSON()).toEqual(todo().toJSON());
  });

  it('getFlow is one flows call with its name, and null when no flow has it', async () => {
    const client = {
      flows: jest.fn()
        .mockResolvedValueOnce([{ name: 'Todo', flow: todo().toJSON() }])
        .mockResolvedValueOnce([]),
      queryLinks: jest.fn(),
    };
    const proxy = createProxy(client);

    expect((await proxy.getFlow('Todo'))?.flowUri).toBe(todo().flowUri);
    expect(await proxy.getFlow('Missing')).toBeNull();

    expect(client.flows.mock.calls).toEqual([['test-uuid', ['Todo']], ['test-uuid', ['Missing']]]);
    expect(client.queryLinks).not.toHaveBeenCalled();
  });
});
