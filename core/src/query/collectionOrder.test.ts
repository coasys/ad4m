/** The order of an ordered relation. The rule is ADAM's, so these pin the cases that can differ. */
import { orderMembers } from './collectionOrder';
import { LIST_HEAD } from './terms';

const member = (target: string, second: number) => ({
  target,
  time: `2026-01-01T00:00:${String(second).padStart(2, '0')}.000Z`,
});
const move = (item: string, after: string, pid: string) => ({ predicate: 'p', item, after, pid });

const members = [member('b', 2), member('a', 1), member('c', 3)];

describe('orderMembers', () => {
  it('puts the members in the order of their links when no entry moved one', () => {
    expect(orderMembers(members, [])).toEqual(['a', 'b', 'c']);
  });

  it('follows the entries from the head of the list', () => {
    const entries = [move('c', LIST_HEAD, '1'), move('a', 'c', '2'), move('b', 'a', '3')];
    expect(orderMembers(members, entries)).toEqual(['c', 'a', 'b']);
  });

  it('puts the later of two items after the same item first', () => {
    const entries = [move('a', LIST_HEAD, '1'), move('b', 'a', '2'), move('c', 'a', '3')];
    expect(orderMembers(members, entries)).toEqual(['a', 'c', 'b']);
  });

  it('takes the last move of each item', () => {
    const entries = [move('a', LIST_HEAD, '1'), move('b', 'a', '2'), move('a', 'b', '3'), move('b', LIST_HEAD, '4')];
    expect(orderMembers(members, entries)).toEqual(['b', 'a', 'c']);
  });

  it('keeps the place of a removed item for the items that follow it', () => {
    const entries = [move('x', LIST_HEAD, '1'), move('c', 'x', '2'), move('a', 'c', '3')];
    expect(orderMembers(members, entries)).toEqual(['c', 'a', 'b']);
  });
});
