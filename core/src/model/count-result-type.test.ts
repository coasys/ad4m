/**
 * `count()` asks for the count, so it throws when the executor's answer has no
 * `totalCount` instead of reporting zero matches.
 */
import { Ad4mModel } from './Ad4mModel';
import { Model, Property } from './decorators';
import { PerspectiveProxy } from '../perspectives/PerspectiveProxy';

describe('an answer without the count that was asked for', () => {
  @Model({ name: 'CountedNote' })
  class CountedNote extends Ad4mModel {
    @Property({ through: 'cn://title' })
    title: string = '';
  }

  // A perspective whose executor answers every model query without `totalCount`.
  const perspective = new PerspectiveProxy(
    { uuid: 'cn-uuid', name: 'cn', owners: [], sharedUrl: null, neighbourhood: null, state: 'Synced' } as any,
    new Proxy({} as any, {
      get: (_target, method: string) => {
        if (method === 'then') return undefined;
        return async () => {
          if (method === 'modelQuery') return { instances: [] };
          throw new Error(`unexpected RPC ${method}`);
        };
      },
    }),
  );

  it.each([
    ['Model.count', () => CountedNote.count(perspective)],
    ['Ad4mModel.of(Model).count', () => Ad4mModel.of(CountedNote).count(perspective)],
    ['Ad4mModel.of(name).count', () => Ad4mModel.of('CountedNote').count(perspective)],
  ])('%s throws naming totalCount', async (_name, call) => {
    await expect(call()).rejects.toThrow(/totalCount/);
  });
});
