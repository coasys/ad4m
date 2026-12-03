/**
 * The reads of `Ad4mModel`, on the query compiler (`../query`).
 *
 * `lowerQuery` makes the query object of the compiler from a {@link Query}. `findBySparql` reads it
 * once and `watchBySparql` keeps it up to date. Each of them makes an instance of a model class from
 * each row.
 *
 * A part of a {@link Query} that the compiler cannot answer correctly fails with an error.
 */
import type { CallOptions } from '../apiClient';
import type { LiveOptions, LiveQuery } from '../perspectives/LiveQuery';
import type { PerspectiveProxy } from '../perspectives/PerspectiveProxy';
import type { Aggregation, AuthorTest, Edge, Filter, IncludeSpec, ReadIncludeMap, ReadQuery, SortKey, Walk } from '../query/ir';
import { instancesOf, type ReadPerspective, type ReadResult, readRows, watchRows } from '../query/read';
import { catalog as decorators, type ShapeCatalog } from '../query/shape';
import { isIriText, refuse, values } from '../query/terms';
import type { Ad4mModel } from './Ad4mModel';
import { getRelationsMetadata, registeredModels } from './decorators';
import { resolveParentPredicate } from './parent';
import type {
  AuthorCondition,
  IncludeMap,
  IncludeProjection,
  Page,
  Query,
  RelationSubQuery,
  Scope,
  TraverseScope,
  Where,
} from './types';
import { isContainedScope, isContainmentTraversal, isTraverseScope } from './types';

type ModelClass = typeof Ad4mModel;

/**
 * What an app adds to the reads of its model classes. An app sets it on `Ad4mModel.readHooks`, or on
 * one class. A read of several classes uses the hooks of the first class.
 *
 * The hooks apply to each read of `Ad4mModel`: the one-time reads, the live reads, `get()` and the
 * read after `save()`.
 */
export interface ReadHooks {
  /** The shapes of the model classes. With none, the shapes are what the decorators say. */
  catalog?: ShapeCatalog;
  /** Make the `parent` of a caller into a {@link Scope}. An app uses this for a form of its own. */
  parent?: (parent: unknown) => Scope;
  /** Change the instances of a read before the caller gets them. */
  instances?: (instances: unknown[], perspective: PerspectiveProxy) => void;
}

const QUANTIFIERS = ['some', 'none'] as const;
const CONDITIONS = ['not', 'between', 'lt', 'lte', 'gt', 'gte', 'contains', 'eq', 'author', ...QUANTIFIERS];
const TIME_ORDERS = ['createdAt', 'updatedAt'];

/** The keys of a {@link Query} that a relation sub-query cannot have. */
const TOP_ONLY = ['parent', 'count', 'after'];
const QUERY_KEYS = [
  ...TOP_ONLY,
  'properties',
  'include',
  'includeAll',
  'preferClasses',
  'where',
  'order',
  'offset',
  'limit',
  'linkStatus',
  'links',
];

function checkKeys(query: object, allowed: readonly string[], where: string): void {
  const unknown = Object.entries(query).filter(([key, value]) => value !== undefined && !allowed.includes(key));
  if (unknown.length) refuse(`${unknown.map(([key]) => key).join(', ')} in ${where}`);
}

/** `timestamp` is the name that a query can also use for the time of creation. */
const fieldName = (name: string): string => (name === 'timestamp' ? 'createdAt' : name);

const list = <T>(value: T | T[]): T[] => (Array.isArray(value) ? value : [value]);

function authorTest(author: AuthorCondition): AuthorTest {
  if (typeof author === 'string' || Array.isArray(author)) return { in: list(author) };
  checkKeys(author, ['not', 'contains'], 'an author condition');
  return {
    ...(author.not !== undefined ? { notIn: list(author.not) } : {}),
    ...(author.contains !== undefined ? { contains: author.contains } : {}),
  };
}

/** The test of one field. */
function condition(field: string, value: unknown): Filter {
  if (Array.isArray(value)) return { field, op: 'in', value };
  if (value === null || typeof value !== 'object') return { field, op: 'eq', value: value as string };
  checkKeys(value, CONDITIONS, `the condition on ${field}`);
  const ops = value as Record<string, any>;
  const author = ops.author === undefined ? {} : { author: authorTest(ops.author) };
  const leaf = (op: Extract<Filter, { field: string }>['op'], operand: any): Filter => ({
    field,
    op,
    value: operand,
    ...author,
  });
  const tests: Filter[] = [];
  if (QUANTIFIERS.some((op) => ops[op] !== undefined)) {
    const other = Object.keys(ops).find((key) => ![...QUANTIFIERS, 'author'].includes(key));
    if (other) refuse(`\`some\` or \`none\` with \`${other}\` on ${field}`);
    for (const op of QUANTIFIERS) {
      const where = ops[op];
      if (where === undefined) continue;
      tests.push({ rel: field, op, ...(Object.keys(where).length ? { where: filterOf(where) } : {}), ...author });
    }
    return tests.length === 1 ? tests[0] : { and: tests };
  }
  if (ops.eq !== undefined) {
    if (['not', 'between', 'lt', 'lte', 'gt', 'gte', 'contains'].some((op) => ops[op] !== undefined)) {
      refuse(`eq with another operator on ${field}`);
    }
    tests.push(leaf(Array.isArray(ops.eq) ? 'in' : 'eq', ops.eq));
  }
  if (ops.not !== undefined) tests.push(leaf(Array.isArray(ops.not) ? 'nin' : 'ne', ops.not));
  if (ops.between !== undefined) tests.push(leaf('gte', ops.between[0]), leaf('lte', ops.between[1]));
  for (const op of ['lt', 'lte', 'gt', 'gte'] as const) {
    if (ops[op] !== undefined) tests.push(leaf(op, ops[op]));
  }
  if (ops.contains !== undefined) {
    tests.push({ field, op: 'contains', value: ops.contains, caseSensitive: true, ...author });
  }
  // An author alone asks that this author wrote a link of the field.
  if (!tests.length) return ops.author === undefined ? { and: [] } : leaf('exists', true);
  return tests.length === 1 ? tests[0] : { and: tests };
}

/** The keys of a `where` object that are not a field of the class. */
const NOT_A_FIELD = ['id', 'author', 'createdAt', 'updatedAt', 'OR', 'AND', 'NOT'];

/** One test of an author that holds when each of the two holds. */
function bothAuthors(a: AuthorTest, b: AuthorTest): AuthorTest {
  if (a.contains !== undefined && b.contains !== undefined && a.contains !== b.contains) {
    refuse('two `contains` conditions on the author of one link');
  }
  const allowed = a.in && b.in ? a.in.filter((did) => b.in!.includes(did)) : (a.in ?? b.in);
  const barred = [...(a.notIn ?? []), ...(b.notIn ?? [])];
  const contains = a.contains ?? b.contains;
  return {
    ...(allowed ? { in: allowed } : {}),
    ...(barred.length ? { notIn: barred } : {}),
    ...(contains !== undefined ? { contains } : {}),
  };
}

/**
 * `filter`, with `author` as one more condition on the author of the link that each test reads.
 * `none` stays as it is: "this agent linked none" holds for more instances than "there is none".
 */
function writtenBy(filter: Filter, author: AuthorTest): Filter {
  if ('and' in filter) return { and: filter.and.map((f) => writtenBy(f, author)) };
  if (!('field' in filter) && !('rel' in filter && filter.op !== 'none')) return filter;
  return { ...filter, author: filter.author ? bothAuthors(filter.author, author) : author };
}

/**
 * An `author` beside a condition on a field means two things together: that agent made the instance,
 * and that agent wrote the link that agrees with the condition. Without the second, an agent can put
 * a link on the instance of a different agent and the query accepts it. The `author` of one object
 * does not go into its `AND`, `OR` and `NOT` objects.
 */
function filterOf(where: Where): Filter {
  const author = where.author;
  const tests = Object.entries(where).flatMap(([key, value]): Filter[] => {
    if (value === undefined) return [];
    if (key === 'OR') return [{ or: (value as Where[]).map(filterOf) }];
    if (key === 'AND') return [{ and: (value as Where[]).map(filterOf) }];
    if (key === 'NOT') return [{ not: filterOf(value as Where) }];
    if (key === 'producedByFlow') return refuse('producedByFlow below the top level of `where`');
    const field = fieldName(key);
    const test = condition(field, value);
    if (author === undefined || NOT_A_FIELD.includes(field)) return [test];
    return [writtenBy(test, authorTest(author as AuthorCondition))];
  });
  return tests.length === 1 ? tests[0] : { and: tests };
}

function sortOf(order: Query['order']): SortKey[] | undefined {
  if (!order) return undefined;
  return Object.entries(order).map(([key, direction]) => {
    const by = fieldName(key);
    const dir = String(direction).toUpperCase() === 'DESC' ? 'desc' : 'asc';
    // An instance with no value comes last, in each direction. Each instance has its times.
    return TIME_ORDERS.includes(by) ? { by, dir } : { by, dir, nulls: 'last' };
  });
}

function statusOf(linkStatus: Query['linkStatus']): ReadQuery['linkStatus'] {
  return linkStatus ? (linkStatus.toLowerCase() as 'shared' | 'local') : undefined;
}

/** The first of `classes` that declares `relation`, with the metadata of the relation. */
function relationOf(classes: readonly ModelClass[], relation: string) {
  for (const cls of classes) {
    const metadata = getRelationsMetadata(cls)[relation];
    if (metadata) return metadata;
  }
  return undefined;
}

interface Includes {
  include?: ReadIncludeMap;
  aggregate?: Aggregation[];
}

/** One query has one link status. */
function sameStatus(sub: Query, status: ReadQuery['linkStatus'], key: string): void {
  if (sub.linkStatus != null && statusOf(sub.linkStatus) !== status) {
    refuse(`a linkStatus on the include ${key} that is not the linkStatus of the query`);
  }
}

/** The relations and the `$` projections of an include map, against the classes that hold them. */
function includesOf(
  classes: readonly ModelClass[],
  map: IncludeMap | undefined,
  status: ReadQuery['linkStatus'],
): Includes {
  const include: ReadIncludeMap = {};
  const aggregate: Aggregation[] = [];
  for (const [key, value] of Object.entries(map ?? {})) {
    if (!value) continue;
    if (key.startsWith('$')) {
      const projection = value as IncludeProjection;
      checkKeys(projection, ['from', 'count', 'transitive', 'where', 'limit', 'order'], `the projection ${key}`);
      const filter = projection.where ? filterOf(projection.where) : undefined;
      if (projection.count) {
        aggregate.push({ as: key, over: projection.from, fn: 'count', filter, transitive: projection.transitive });
        continue;
      }
      if (projection.transitive) refuse(`the projection ${key}, which is transitive and not a count`);
      const relation = relationOf(classes, projection.from);
      include[key] = {
        over: projection.from,
        filter,
        sort: sortOf(projection.order),
        page: projection.limit === undefined ? undefined : { limit: projection.limit },
        first: projection.limit === 1,
        // With no target class and no `polymorphic`, there is no class to read the members as.
        ids: !relation?.target && !relation?.polymorphic,
      };
      continue;
    }
    if (value === true) {
      include[key] = true;
      continue;
    }
    include[key] = includeSpec(classes, key, value as RelationSubQuery, status);
  }
  return {
    ...(Object.keys(include).length ? { include } : {}),
    ...(aggregate.length ? { aggregate } : {}),
  };
}

function includeSpec(
  classes: readonly ModelClass[],
  key: string,
  sub: RelationSubQuery,
  status: ReadQuery['linkStatus'],
): IncludeSpec {
  checkKeys(sub, [...QUERY_KEYS.filter((k) => !TOP_ONLY.includes(k)), 'polymorphic'], `the include ${key}`);
  sameStatus(sub, status, key);
  const target = relationOf(classes, key)?.target?.() as ModelClass | undefined;
  const targets = target ? [target] : [];
  const nested = sub.includeAll ? (target?.withIncludeAll([target], sub) ?? sub) : sub;
  if (sub.includeAll && !target) refuse(`includeAll on the include ${key}, which names no target class`);
  return {
    filter: sub.where ? filterOf(sub.where) : undefined,
    sort: sortOf(sub.order),
    page: sub.limit === undefined && sub.offset === undefined ? undefined : { limit: sub.limit, offset: sub.offset },
    select: sub.properties,
    ...includesOf(targets, nested.include, status),
    links: sub.links,
    polymorphic: sub.polymorphic,
    preferClasses: sub.preferClasses?.map(classIri),
  };
}

/** The IRI of a class that a query names by its class name or by its IRI. */
function classIri(name: string): string {
  const named = (registeredModels() as ModelClass[]).find((cls) => (cls as { className?: string }).className === name);
  return named ? named.queriedAs() : name;
}

/** The walk of a `parent` scope, for one class. */
function walkOf(model: ModelClass, parent: Scope): Walk {
  const containment = isContainedScope(parent) || isContainmentTraversal(parent);
  const edges = (): Edge[] =>
    containment
      ? (model.readHooks.catalog ?? decorators).containment()
      : [{ predicate: resolveParentPredicate(parent, model) }];
  if (!isTraverseScope(parent)) {
    checkKeys(parent, containment ? ['id'] : ['id', 'predicate', 'model', 'field'], '`parent`');
    return { ids: [(parent as { id: string }).id], edges: edges() };
  }
  const walk = parent as TraverseScope;
  checkKeys(
    walk,
    ['ids', 'predicate', 'model', 'field', 'transitive', 'direction', 'limitPerAnchor', 'maxDepth', 'levels'],
    '`parent`',
  );
  return {
    ids: list(walk.ids),
    edges: edges(),
    inbound: walk.direction === 'in',
    transitive: walk.transitive,
    maxDepth: walk.maxDepth,
    limitPerAnchor: walk.limitPerAnchor,
    levels: walk.levels,
  };
}

/** One query has one walk, so all the classes must resolve the `parent` scope in the same way. */
function sharedWalk(classes: readonly ModelClass[], parent: Scope): Walk {
  const walks: Walk[] = [];
  let failure: unknown;
  for (const cls of classes) {
    try {
      walks.push(walkOf(cls, parent));
    } catch (error) {
      failure ??= error;
    }
  }
  if (!walks.length) throw failure;
  if (new Set(walks.map((walk) => JSON.stringify(walk))).size > 1) {
    throw new Error(
      'parent(): the classes resolve the parent scope to different predicates; ' +
        'pass the predicate itself (or a `field`) so they share one scope',
    );
  }
  return walks[0];
}

/**
 * The query object of the compiler for a query of `classes`. `where.producedByFlow` is not part of
 * it: the executor decides which instances are outputs of a flow, so the read asks it.
 */
export function lowerQuery(classes: readonly ModelClass[], query: Query): ReadQuery {
  if (!classes.length) throw new Error('A query over several classes needs at least one class');
  checkKeys(query, QUERY_KEYS, 'the query');
  const status = statusOf(query.linkStatus);
  const expanded = classes[0].withIncludeAll([...classes], query);
  const translate = classes[0].readHooks.parent;
  return {
    filter: query.where ? filterOf(query.where) : undefined,
    sort: sortOf(query.order),
    limit: query.limit,
    offset: query.offset,
    select: query.properties,
    ...includesOf(classes, expanded.include, status),
    walk: query.parent ? sharedWalk(classes, translate ? translate(query.parent) : query.parent) : undefined,
    linkStatus: status,
    preferClasses: query.preferClasses?.map(classIri),
    links: query.links,
    after: query.after,
    count: query.count,
  };
}

/** The model class that an app registered under `className`. */
export function modelByName(className: string): ModelClass {
  const found = (registeredModels() as ModelClass[]).filter(
    (cls) => (cls as { className?: string }).className === className,
  );
  if (found.length !== 1) {
    throw new Error(
      found.length
        ? `Several registered model classes have the name ${className}; read with the class itself`
        : `No registered model class has the name ${className}`,
    );
  }
  return found[0];
}

/** The page of a result, with an instance of its class for each row. */
function pageOf<T>(
  classes: readonly ModelClass[],
  perspective: PerspectiveProxy,
  result: ReadResult,
  query: ReadQuery,
): Page<T> {
  const { instances: _instances, ...rest } = result;
  const results = instancesOf<T>(perspective, result, query);
  classes[0].readHooks.instances?.(results, perspective);
  return { ...rest, results } as Page<T>;
}

/** The query without `where.producedByFlow`, and the ids that the flow names. */
async function flowOutputs(
  perspective: PerspectiveProxy,
  query: Query,
): Promise<{ query: Query; ids?: string[] }> {
  const { producedByFlow, ...where } = query.where ?? {};
  if (!producedByFlow) return { query };
  const { flow, state } = producedByFlow as { flow: string; state?: string };
  const outputs = await perspective.flowValidOutputs(flow, state);
  return { query: { ...query, where: where as Where }, ids: outputs.map((valid) => valid.output.id) };
}

/** The links that the mint of a flow receipt writes (`flow_instance/produced.rs` of the executor). */
const RECEIPT_LINKS = `SELECT ?s ?p ?o WHERE {
  VALUES ?p { <ad4m://flow/flow_receipt> <ad4m://flow/receipt> <ad4m://flow/receipt_content> }
  ?s ?p ?o
}`;

/**
 * The ids of the valid outputs of a flow, for a live read. A change of them is not a change of the
 * queried instances, so this also watches what can change them: the receipt links, and the links of
 * each instance that was a valid output during this read (an edit makes an output not valid, and an
 * edit back makes it valid again).
 */
function watchedOutputs(perspective: PerspectiveProxy, asked: Query): (source: ReadPerspective) => Promise<string[]> {
  const seen = new Set<string>();
  return async (source) => {
    await source.querySparql(RECEIPT_LINKS);
    const ids = (await flowOutputs(perspective, asked)).ids!;
    ids.filter(isIriText).forEach((id) => seen.add(id));
    if (seen.size) {
      await source.querySparql(`SELECT ?s ?p ?o WHERE { ${values('?s', [...seen])} ?s ?p ?o }`);
    }
    return ids;
  };
}

/**
 * The classes behind `models`. An app can read through a stand-in of a class: a proxy that gives the
 * statics and the prototype of the class. The metadata of the decorators is on the class only.
 */
const classesOf = (models: readonly ModelClass[]): ModelClass[] =>
  models.map((model) => model.prototype.constructor as ModelClass);

/** One read of `query` over `classes`. */
export async function findBySparql<T = Ad4mModel>(
  models: readonly ModelClass[],
  perspective: PerspectiveProxy,
  query: Query = {},
  options?: CallOptions,
): Promise<Page<T>> {
  const classes = classesOf(models);
  const asked = classes[0]?.withIncludeAll([...classes], query) ?? query;
  const { query: lowered, ids } = await flowOutputs(perspective, asked);
  const read = { ...lowerQuery(classes, lowered), ids };
  const result = await readRows(classes, perspective, read, { ...options, catalog: classes[0].readHooks.catalog });
  return pageOf<T>(classes, perspective, result, read);
}

/**
 * A live read of `query` over `classes`. A cursor is not part of it: a live query keeps one result up
 * to date, it does not go through pages.
 */
export function watchBySparql<T = Ad4mModel>(
  models: readonly ModelClass[],
  perspective: PerspectiveProxy,
  query: Query = {},
  options: LiveOptions = {},
): LiveQuery<Page<T>> {
  const classes = classesOf(models);
  const { after: _after, ...cursorless } = query;
  const asked = classes[0]?.withIncludeAll([...classes], cursorless) ?? cursorless;
  const { producedByFlow, ...where } = asked.where ?? {};
  const read = lowerQuery(classes, producedByFlow ? { ...asked, where: where as Where } : asked);
  return watchRows(classes, perspective, read, (result) => pageOf<T>(classes, perspective, result, read), {
    ...options,
    catalog: classes[0].readHooks.catalog,
    ids: producedByFlow ? watchedOutputs(perspective, asked) : undefined,
  });
}
