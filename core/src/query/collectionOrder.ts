/**
 * The order of an ordered relation, from its `ad4m://collection_order` entries.
 *
 * This is the replicated growable array that ADAM applies when it reads a collection. An entry says
 * that `item` follows `after`, and `pid` is the id of the move. The reader must give the same order as
 * ADAM, so a change to ADAM's rule is a change here.
 */
import { LIST_HEAD } from './terms';

export interface OrderEntry {
  predicate: string;
  item: string;
  /** The id of the move. A later move has a greater id. */
  pid: string;
  /** The item that this item follows. Absent for the start of the list. */
  after?: string;
}

export interface Member {
  target: string;
  /** The time of the link that makes the target a member. */
  time: string;
}

const compare = (a: string, b: string): number => (a < b ? -1 : a > b ? 1 : 0);

export function isOrderEntry(value: unknown): value is OrderEntry {
  const entry = value as Partial<OrderEntry> | null;
  return typeof entry?.predicate === 'string' && typeof entry.item === 'string' && typeof entry.pid === 'string';
}

/**
 * The members in their stored order. A member that no entry reaches comes after them, in the order of
 * its link. With no entry, all members are in the order of their links.
 */
export function orderMembers(members: readonly Member[], entries: readonly OrderEntry[]): string[] {
  const byTime = [...members]
    .sort((a, b) => Date.parse(a.time) - Date.parse(b.time) || compare(a.target, b.target))
    .map((m) => m.target);
  const unordered = [...new Set(byTime)];
  if (!entries.length) return unordered;

  // The last move of each item.
  const moves = new Map<string, { pid: string; after: string }>();
  for (const entry of entries) {
    const after = entry.after ?? LIST_HEAD;
    const known = moves.get(entry.item);
    if (!known || compare(entry.pid, known.pid) > 0 || (entry.pid === known.pid && compare(after, known.after) > 0)) {
      moves.set(entry.item, { pid: entry.pid, after });
    }
  }

  const followers = new Map<string, Array<{ item: string; pid: string }>>();
  for (const [item, { pid, after }] of moves) {
    const list = followers.get(after) ?? [];
    list.push({ item, pid });
    followers.set(after, list);
  }

  const present = new Set(unordered);
  const seen = new Set<string>();
  const out: string[] = [];
  // Depth first from the head. The stack holds the follower with the greatest id at the top.
  const push = (stack: string[], after: string) => {
    const list = (followers.get(after) ?? []).sort((a, b) => compare(a.pid, b.pid) || compare(a.item, b.item));
    for (const { item } of list) stack.push(item);
  };
  const stack: string[] = [];
  push(stack, LIST_HEAD);
  while (stack.length) {
    const item = stack.pop()!;
    if (seen.has(item)) continue;
    seen.add(item);
    // An item that was removed keeps its place for the items that follow it.
    if (present.has(item)) out.push(item);
    push(stack, item);
  }
  const placed = new Set(out);
  return [...out, ...unordered.filter((id) => !placed.has(id))];
}
