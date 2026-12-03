/**
 * The read: a query object, asked of a perspective as plain SPARQL.
 *
 * ADAM keeps each link as a direct triple with a reifier that holds its author and time, and it keeps
 * a type index for each class: `GRAPH derived:all { ?s a <Class> }`. The default graph of
 * `perspective.querySparql` holds only the links that the caller can see and whose proof is valid.
 *
 * A read has three steps:
 *
 * 1. The id query selects the instances: the class from the type index, the filter, the order, the
 *    page and the walk (`where.ts`).
 * 2. The row reader reads the fields, the included records and the counts (`rows.ts`).
 * 3. The model class of each row makes the instance from it.
 *
 * A live read does the same, and watches each query that it asks (`live.ts`).
 *
 * A read that SPARQL cannot answer correctly fails with a `SparqlRefusal`. Nothing else answers it.
 */
import type { CallOptions } from '../apiClient';
import type { LiveOptions, LiveQuery } from '../perspectives/LiveQuery';
import type { Filter, ReadIncludeMap, ReadQuery, SortKey, Walk } from './ir';
import { createLiveRead, type WatchedPerspective } from './live';
import { linkNames, type Row, type RowPerspective, RowReader } from './rows';
import { catalog as decorators, type ModelClass, type ReadShape, type ShapeCatalog } from './shape';
import { isIriText, refuse, SUBJECT_CLASSES_KEY, SUBJECT_CLASS_KEY } from './terms';
import { type Cursor, datasetOf, type IdQuery, isPath, WhereCompiler } from './where';

/** What a read needs from a perspective. `PerspectiveProxy` has it. */
export interface ReadPerspective extends RowPerspective {
  owners?: readonly string[];
}

export interface ReadOptions extends CallOptions {
  /** What an app knows about its classes. With none, what the decorators say. */
  catalog?: ShapeCatalog;
}

export interface ReadInstance {
  /** The class that the instance is read as. */
  shape: ReadShape;
  row: Row;
}

export interface ReadResult {
  instances: ReadInstance[];
  /** The number of instances before `limit` and `offset`, when the query asks for `count`. */
  totalCount?: number;
  /** The `after` of the next page, when a cursor read gave a full page. */
  nextCursor?: string;
}

/** The order of a read that asks for none. */
const OLDEST_FIRST: SortKey[] = [{ by: 'createdAt', dir: 'asc' }];

interface Plan {
  /** The classes, in the order in which one claims an instance of two of them. */
  shapes: ReadShape[];
  query: ReadQuery;
  catalog: ShapeCatalog;
  where: WhereCompiler;
  reader: RowReader;
}

interface Found {
  id: string;
  /** The position of the class in `Plan.shapes`. */
  shape: number;
  /** The creation time, when the id query orders by it. */
  time?: string;
}

interface Selection {
  found: Found[];
  totalCount?: number;
  nextCursor?: string;
}

const found = (rows: Array<Record<string, string | undefined>>): Found[] =>
  rows.flatMap((row) => (row.s ? { id: row.s, shape: Number(row._class ?? 0), time: row.c } : []));

/**
 * The classes of a read. A class in `prefer` comes first, then the class that requires the most
 * fields, then the one that extends the most.
 */
function shapesOfRead(catalog: ShapeCatalog, models: readonly ModelClass[], prefer: readonly string[]): ReadShape[] {
  if (!models.length) refuse('a read of no class');
  const all = models.flatMap((model) => catalog.shapesOf(model));
  const unique = [...new Map(all.map((shape) => [shape.classIri, shape])).values()];
  const rank = (shape: ReadShape) => {
    const at = prefer.indexOf(shape.classIri);
    return at < 0 ? prefer.length : at;
  };
  return unique.sort((a, b) => rank(a) - rank(b) || b.required - a.required || b.depth - a.depth);
}

function planOf(
  models: readonly ModelClass[],
  perspective: ReadPerspective,
  query: ReadQuery,
  options: ReadOptions,
): Plan {
  const { catalog = decorators, ...call } = options;
  const where = new WhereCompiler(datasetOf(perspective, query.linkStatus));
  const hasCall = call.signal !== undefined || Object.keys(call).length > 0;
  const shapes = shapesOfRead(catalog, models, query.preferClasses ?? []);
  // Before the first query, so that a wrong `links` key fails when no instance matches too.
  for (const shape of shapes) linkNames(shape, query.links ?? []);
  return {
    shapes,
    query,
    catalog,
    where,
    reader: new RowReader(perspective, where, catalog, hasCall ? call : undefined),
  };
}

/** The ids that the filter requires, so the query can start from them. */
function requiredIds(filter: Filter | undefined): string[] | undefined {
  if (!filter) return undefined;
  if ('and' in filter) return filter.and.map(requiredIds).find(Boolean);
  if (!('field' in filter) || filter.field !== 'id' || (filter.op !== 'eq' && filter.op !== 'in')) return undefined;
  const list = Array.isArray(filter.value) ? filter.value : [filter.value];
  return list.every((x): x is string => typeof x === 'string' && isIriText(x)) ? list : undefined;
}

/** A cursor holds the direction of its page: a read in the other direction gives a wrong page. */
const encodeCursor = (dir: SortKey['dir'], cursor: Cursor): string => JSON.stringify([dir, cursor.time, cursor.id]);

function decodeCursor(after: string, dir: SortKey['dir']): Cursor | undefined {
  if (after === '') return undefined;
  let parts: unknown;
  try {
    parts = JSON.parse(after);
  } catch {
    parts = undefined;
  }
  if (!Array.isArray(parts) || parts.length !== 3 || !parts.every((part) => typeof part === 'string')) {
    return refuse(`the cursor ${after}, which no page gave`);
  }
  if (parts[0] !== dir) return refuse('a cursor from a page in the other direction');
  return { time: parts[1], id: parts[2] };
}

/** The cursor of a query, and the checks that a cursor page needs. */
function cursorOf(query: ReadQuery): Cursor | undefined {
  if (query.after === undefined) return undefined;
  const sort = query.sort?.length ? query.sort : OLDEST_FIRST;
  if (sort.length !== 1 || sort[0].by !== 'createdAt') refuse('a cursor with an order that is not the time of creation');
  if (query.limit === undefined) refuse('a cursor with no limit');
  if (query.offset) refuse('a cursor with an offset');
  if (query.walk?.levels || query.walk?.limitPerAnchor !== undefined) {
    refuse('a cursor with a walk that keeps a number of rows for each anchor');
  }
  return decodeCursor(query.after, sort[0].dir);
}

/** Refuse the walk options that cannot go together, because to ignore one gives a wrong answer. */
function checkWalk(walk: Walk): void {
  if (walk.levels && walk.transitive) refuse('`levels` with `transitive`');
  if (walk.levels && walk.limitPerAnchor !== undefined) refuse('`levels` with `limitPerAnchor`');
  if (walk.transitive && walk.limitPerAnchor !== undefined) refuse('`limitPerAnchor` with `transitive`');
  if (walk.maxDepth !== undefined && !walk.transitive) refuse('`maxDepth` without `transitive`');
}

/**
 * The instances that a bounded walk reaches, breadth first. Each depth keeps the first `bound`
 * instances of each anchor that agree with the filter, in the order of the query. The next depth
 * starts from those. No id of `skip` is answered, and no instance is answered two times.
 */
async function bounded(plan: Plan, walk: Walk, levels: readonly number[], skip: readonly string[]): Promise<Found[]> {
  const seen = new Set<string>(skip);
  const out: Found[] = [];
  let frontier = walk.ids;
  for (const bound of levels) {
    if (!frontier.length || bound <= 0) break;
    const rows = await plan.reader.query(
      plan.where.perAnchor(
        {
          shapes: plan.shapes,
          walk: { ...walk, ids: frontier, transitive: false },
          // Before the bound, so that a row that the filter removes does not take a place.
          ids: plan.query.ids?.filter(isIriText),
          filter: plan.query.filter,
          sort: plan.query.sort?.length ? plan.query.sort : OLDEST_FIRST,
          aggregates: plan.query.aggregate ?? [],
        },
        // Two anchors can reach one instance, so ask each anchor for enough to fill its bound.
        bound * frontier.length,
        [...seen],
      ),
    );
    const next: string[] = [];
    for (const anchor of frontier) {
      let kept = 0;
      for (const row of rows) {
        if (kept === bound) break;
        if (row._a !== anchor || !row.s || seen.has(row.s)) continue;
        seen.add(row.s);
        out.push(...found([row]));
        next.push(row.s);
        kept += 1;
      }
    }
    frontier = next;
  }
  return out;
}

/**
 * The nodes that a walk reaches through any node, nearest first. A property path cannot walk more
 * than one edge, and it cannot stop at a depth, so the walk takes one query for each depth.
 */
async function reachable(plan: Plan, walk: Walk): Promise<string[]> {
  const seen = new Set<string>(walk.ids);
  const out: string[] = [];
  let frontier = walk.ids;
  for (let depth = 0; frontier.length && depth < (walk.maxDepth ?? Infinity); depth += 1) {
    const rows = await plan.reader.query(plan.where.steps({ ...walk, ids: frontier }));
    const next: string[] = [];
    for (const { s } of rows) {
      if (!s || seen.has(s)) continue;
      seen.add(s);
      next.push(s);
    }
    out.push(...next);
    frontier = next;
  }
  return out;
}

/** The instances of a read, in order. */
async function selected(plan: Plan): Promise<Selection> {
  const { query, where, reader, shapes } = plan;
  const after = cursorOf(query);
  const nothing: Selection = { found: [], ...(query.count ? { totalCount: 0 } : {}) };
  if (query.walk) checkWalk(query.walk);
  const walk = query.walk && { ...query.walk, ids: query.walk.ids.filter(isIriText) };
  if (walk && !walk.ids.length) return nothing;
  const ids = query.ids?.filter(isIriText) ?? requiredIds(query.filter);
  if (ids && !ids.length) return nothing;

  const id: IdQuery = {
    shapes,
    ids,
    filter: query.filter,
    sort: query.sort?.length ? query.sort : OLDEST_FIRST,
    aggregates: query.aggregate ?? [],
    limit: query.limit,
    offset: query.offset,
    after,
  };

  /** A full cursor page says where the next one starts. */
  const cursorPage = (page: Found[]): Pick<Selection, 'nextCursor'> => {
    const last = page[page.length - 1];
    if (query.after === undefined || !query.limit || page.length < query.limit || !last?.time) return {};
    return { nextCursor: encodeCursor(id.sort[0].dir, { time: last.time, id: last.id }) };
  };

  const run = async (idQuery: IdQuery): Promise<Selection> => {
    const page = query.limit === 0 ? [] : found(await reader.query(where.ids(idQuery)));
    const counted = query.count ? await reader.query(where.total(idQuery)) : undefined;
    return { found: page, ...(counted ? { totalCount: Number(counted[0]?.n ?? 0) } : {}), ...cursorPage(page) };
  };

  // `levels` bounds each depth. The anchors of that walk are never part of the answer, so that a
  // cycle does not give an anchor as its own descendant. `limitPerAnchor` is one step, and an anchor
  // that another anchor holds is part of its answer.
  const bounds =
    walk?.levels ?? (walk?.limitPerAnchor === undefined ? undefined : [walk.limitPerAnchor]);
  const walksInSteps = bounds || (walk?.transitive && (!isPath(walk) || walk.maxDepth !== undefined));
  if (!walk || !walksInSteps) return run({ ...id, walk });

  // The walk chooses among all the instances that it reaches. The filter, the order and the page
  // then apply to what was reached.
  const reached = bounds
    ? (await bounded(plan, walk, bounds, walk.levels ? walk.ids : [])).map((x) => x.id)
    : await reachable(plan, walk);
  if (!reached.length) return nothing;
  const among = ids ? reached.filter((x) => ids.includes(x)) : reached;
  if (!among.length) return nothing;
  if (query.sort?.length || query.after !== undefined) return run({ ...id, ids: among });

  // With no order, the rows come nearest first.
  const matched = new Map(
    found(await reader.query(where.ids({ ...id, ids: among, limit: undefined, offset: undefined }))).map((x) => [
      x.id,
      x,
    ]),
  );
  const all = among.flatMap((x) => matched.get(x) ?? []);
  const from = query.offset ?? 0;
  return {
    found: all.slice(from, query.limit === undefined ? undefined : from + query.limit),
    ...(query.count ? { totalCount: all.length } : {}),
  };
}

async function run(plan: Plan): Promise<ReadResult> {
  const { found: instances, ...rest } = await selected(plan);
  const { select, include, aggregate, links } = plan.query;
  const rows = new Map<number, Map<string, Row>>();
  for (const shape of new Set(instances.map((x) => x.shape))) {
    const ids = instances.filter((x) => x.shape === shape).map((x) => x.id);
    rows.set(shape, await plan.reader.read(plan.shapes[shape], ids, { select, include, aggregate, links }));
  }
  // A read of several classes says which class each row is, and names every class that it is.
  const several = plan.shapes.length > 1;
  const classes = several ? await plan.reader.types(instances.map((x) => x.id)) : undefined;
  return {
    ...rest,
    instances: instances.map(({ id, shape }) => {
      const row = rows.get(shape)!.get(id)!;
      const of = plan.shapes[shape];
      if (!several) return { shape: of, row };
      return {
        shape: of,
        row: { ...row, [SUBJECT_CLASS_KEY]: of.classIri, [SUBJECT_CLASSES_KEY]: [...(classes!.get(id) ?? [])].sort() },
      };
    }),
  };
}

/** The instances that `query` asks of `models`, read once, as plain rows. */
export function readRows(
  models: readonly ModelClass[],
  perspective: ReadPerspective,
  query: ReadQuery,
  options: ReadOptions = {},
): Promise<ReadResult> {
  return new Promise((resolve) => resolve(run(planOf(models, perspective, query, options))));
}

/** The ids that `query` asks of `models`, in order. It reads no other data of the instances. */
export async function readIds(
  models: readonly ModelClass[],
  perspective: ReadPerspective,
  query: ReadQuery,
  options: ReadOptions = {},
): Promise<string[]> {
  return (await selected(planOf(models, perspective, query, options))).found.map((x) => x.id);
}

/**
 * The rows of {@link readRows}, kept up to date. `project` makes what a caller gets from them.
 *
 * `options.ids` is for a set of ids that something outside the query names. Each run of the read asks
 * for it again. The queries that it asks of `source` are watched, so a change of their answers starts
 * the next run.
 */
export function watchRows<T>(
  models: readonly ModelClass[],
  perspective: ReadPerspective & WatchedPerspective,
  query: ReadQuery,
  project: (result: ReadResult) => T,
  options: LiveOptions & Pick<ReadOptions, 'catalog'> & { ids?: (source: ReadPerspective) => Promise<string[]> } = {},
): LiveQuery<T> {
  const { catalog, ids, ...live } = options;
  return createLiveRead(
    perspective,
    async (source) => {
      const asked = ids ? { ...query, ids: await ids(source) } : query;
      return run(planOf(models, source, asked, { catalog }));
    },
    // The shapes hold functions, so a result is compared by its rows.
    (result) => ({
      ...result,
      instances: result.instances.map(({ shape, row }) => ({ classIri: shape.classIri, row })),
    }),
    project,
    live,
  );
}

type IncludeTree = Record<string, unknown>;

/** The include map in the terms of the model classes, which make an instance of each included record. */
function includeTree(include: ReadIncludeMap | undefined): IncludeTree | undefined {
  if (!include) return undefined;
  return Object.fromEntries(
    Object.entries(include).map(([key, spec]) => [
      key,
      spec === true ? true : { include: includeTree(spec.include), properties: spec.select },
    ]),
  );
}

type MakeInstances = (
  perspective: unknown,
  raw: { instances: Row[] },
  include?: IncludeTree,
  properties?: string[],
) => unknown[];

/** An instance of the model class of each row of a result. */
export function instancesOf<T = unknown>(perspective: unknown, result: ReadResult, query: ReadQuery): T[] {
  const include = includeTree(query.include);
  return result.instances.flatMap(({ shape, row }) => {
    const model = shape.model as unknown as { parseModelResult: MakeInstances };
    // The model keeps and changes what it is given, so it gets its own copy.
    return model.parseModelResult.call(model, perspective, { instances: [structuredClone(row)] }, include, query.select);
  }) as T[];
}
