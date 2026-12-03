/**
 * The rows of a read: the fields, the included records and the counts of a list of instances.
 *
 * One query gives all the fields of the instances of one class, with the author and the time of each
 * link from its reifier. The query is a `SELECT`, because a `CONSTRUCT` triple cannot carry them. An
 * include and a count are more queries, each for all the instances of the level together. The rows
 * have the shape that ADAM's model query gives, so the model classes can make instances of them.
 */
import { Literal } from '../Literal';
import { evaluateNodeExpression, type NodeExpression } from '../shacl/NodeExpression';
import { isOrderEntry, type OrderEntry, orderMembers } from './collectionOrder';
import type { LinkRow } from '../model/types';
import type { Aggregation, Filter, ReadIncludeMap, IncludeSpec } from './ir';
import { fieldOfShape, memberClass, timedPredicates, type ReadField, type ReadShape, type ShapeCatalog } from './shape';
import { COLLECTION_ORDER, iri, RDF_JSON, refuse, LOCAL_LINKS, SHARED_LINKS, SUBJECT_CLASS_KEY, values, withPrefixes, xsd } from './terms';
import type { WhereCompiler } from './where';

/** One row of a `querySparql` answer: each variable by name, with its lexical form. */
export type SparqlRow = Record<string, string | undefined>;

export type Row = Record<string, unknown>;

/** What the rows need from a perspective. `PerspectiveProxy` has it. */
export interface RowPerspective {
  /** Where the registry finds the classes of a space. */
  uuid?: string;
  querySparql<T = any>(query: string, options?: any): Promise<T>;
  getExpression(address: string): Promise<{ data?: unknown } | null | undefined>;
}

/** What a read gives for each instance. With no `select`, all the fields of the class. */
export interface RowSpec {
  select?: string[];
  include?: ReadIncludeMap;
  aggregate?: Aggregation[];
  /** Fields or predicate IRIs whose links each row gives as `__links`. */
  links?: string[];
}

const NUMERIC = new Set(['integer', 'decimal', 'double', 'float', 'long', 'int'].map((type) => xsd(type)));

/** The names that each instance answers, whatever its class. */
const UNIVERSAL = ['id', 'author', 'createdAt', 'updatedAt', 'timestamp'];

const byTime = (a: SparqlRow, b: SparqlRow): number =>
  Date.parse(a.t ?? '') - Date.parse(b.t ?? '') || (String(a.o) < String(b.o) ? -1 : 1);

/** The first link of each value, in the order of the links. */
function firstOfEach(links: SparqlRow[]): SparqlRow[] {
  const seen = new Set<string>();
  return links.filter((link) => !seen.has(link.o ?? '') && Boolean(seen.add(link.o ?? '')));
}

/** The value of a link target, in the type that its datatype gives. A signed value reads as its data. */
function decode(link: SparqlRow): unknown {
  const value = link.o ?? '';
  if (link.iri === 'true') return value;
  if (link.dt === RDF_JSON) {
    const parsed = JSON.parse(value) as unknown;
    const signed = parsed as { data?: unknown; author?: unknown; proof?: unknown } | null;
    return signed && typeof signed === 'object' && 'data' in signed && 'author' in signed && 'proof' in signed
      ? signed.data
      : parsed;
  }
  if (link.dt === xsd('boolean')) return value === 'true';
  if (link.dt && NUMERIC.has(link.dt)) return Number(value);
  return value;
}

/** The transform of a field that a language holds, when it declares none: file data as a data URI. */
const DECODE_FILE: NodeExpression = { type: 'function', iri: 'ad4m://fn/defaultFileDecode', args: [] };

/** The address of content in a language (`language://expression`). A `literal:` value holds its own. */
const isExpressionAddress = (value: unknown): value is string =>
  typeof value === 'string' && /^[^\s:/]+:\/\/\S+$/.test(value);

const parseJson = (value: unknown): unknown => {
  if (typeof value !== 'string') return value;
  try {
    return JSON.parse(value) as unknown;
  } catch {
    return value;
  }
};

const strings = (value: unknown): string[] =>
  (Array.isArray(value) ? value : [value]).filter((x): x is string => typeof x === 'string');

/** The fields that a filter names, through its combinators. */
export function filterFields(filter: Filter): string[] {
  if ('and' in filter) return filter.and.flatMap(filterFields);
  if ('or' in filter) return filter.or.flatMap(filterFields);
  if ('not' in filter) return filterFields(filter.not);
  return ['rel' in filter ? filter.rel : filter.field];
}

/** The classes that can match a filter: an instance of another class has no value for one of the fields. */
const declaring = (shapes: Iterable<ReadShape>, filter: Filter | undefined): ReadShape[] => {
  const named = filter ? filterFields(filter).filter((name) => !UNIVERSAL.includes(name)) : [];
  return [...new Set(shapes)].filter((shape) => named.every((name) => fieldOfShape(shape, name)));
};

/** One `links` key: its name in `__links`, its predicate, and whether only Local links count. */
export interface WantedLinks {
  name: string;
  predicate: string;
  local: boolean;
}

/** The links that each `links` key asks for. `__links` holds only the links that go out from a row. */
export function linkNames(shape: ReadShape, names: string[]): WantedLinks[] {
  const localPredicates = new Set([...shape.fields.values()].filter((f) => f.local).map((f) => f.predicate));
  return names.map((name) => {
    const field = fieldOfShape(shape, name);
    if (field?.reverse) return refuse(`the links of ${shape.name}.${name}, which is a reverse relation`);
    if (field?.getter) return refuse(`the links of ${shape.name}.${name}, which is a getter`);
    if (!field && !name.includes(':')) return refuse(`the links of ${shape.name}.${name}, which is not a field`);
    const predicate = field?.predicate ?? name;
    return { name, predicate, local: localPredicates.has(predicate) };
  });
}

export class RowReader {
  private readonly contents = new Map<string, Promise<unknown>>();

  constructor(
    private readonly perspective: RowPerspective,
    private readonly where: WhereCompiler,
    private readonly catalog: ShapeCatalog,
    private readonly options?: unknown,
  ) {}

  async query(sparql: string): Promise<SparqlRow[]> {
    const rows = await this.perspective.querySparql<SparqlRow[]>(sparql, this.options);
    return Array.isArray(rows) ? rows : [];
  }

  /** The class IRIs that the type index gives each id. */
  async types(ids: string[]): Promise<Map<string, Set<string>>> {
    const out = new Map<string, Set<string>>();
    if (!ids.length) return out;
    const rows = await this.query(
      withPrefixes(`SELECT ?o ?c WHERE {\n  ${values('?o', ids)}\n  GRAPH ${this.where.dataset.types} { ?o a ?c }\n}`),
    );
    for (const { o, c } of rows) {
      if (!o || !c) continue;
      out.set(o, (out.get(o) ?? new Set<string>()).add(c));
    }
    return out;
  }

  /**
   * The registered class that each id is read as. A class in `prefer` comes first, in that order.
   * Then a class that can have instances comes before an abstract one, then the class that requires
   * the most fields, then the one that extends the most.
   */
  async classify(ids: string[], prefer: readonly string[] = []): Promise<Map<string, ReadShape>> {
    const rank = (shape: ReadShape) => {
      const at = prefer.indexOf(shape.classIri);
      return at < 0 ? prefer.length : at;
    };
    const out = new Map<string, ReadShape>();
    for (const [id, classes] of await this.types(ids)) {
      const shapes = [...classes]
        .sort()
        .flatMap((classIri) => this.catalog.shapeOfIri(classIri, this.perspective) ?? [])
        .sort(
          (a, b) =>
            rank(a) - rank(b) ||
            Number(a.abstract) - Number(b.abstract) ||
            b.required - a.required ||
            b.depth - a.depth,
        );
      if (shapes.length) out.set(id, shapes[0]);
    }
    return out;
  }

  private content(address: string): Promise<unknown> {
    let content = this.contents.get(address);
    if (!content) {
      // An address that no language answers stays as it is.
      content = this.perspective.getExpression(address).then(
        (expression) => (expression ? parseJson(expression.data) : address),
        () => address,
      );
      this.contents.set(address, content);
    }
    return content;
  }

  /** The values that the getter of a field computes, for each id. */
  private async computed(field: ReadField, ids: string[]): Promise<Map<string, unknown>> {
    // A getter is SPARQL on all the links of the dataset, so it cannot read the Shared links alone.
    if (this.where.dataset.sharedOnly) return refuse(`the getter of ${field.name} in a read of the Shared links`);
    const getter = field.getter!.trim();
    const sources = values('?source', ids);
    const out = new Map<string, unknown>();

    if (/^ASK/i.test(getter)) {
      const body = getter.split('<Base>').join('?source');
      const rows = await this.query(
        `SELECT ?source WHERE { ${sources} ${body.slice(body.indexOf('{') + 1, body.lastIndexOf('}'))} }`,
      );
      const matched = new Set(rows.map((row) => row.source));
      for (const id of ids) out.set(id, matched.has(id));
      return out;
    }
    if (!/^SELECT/i.test(getter)) return refuse(`the getter of ${field.name} is not a SELECT or an ASK`);

    let query = getter.split('<Base>').join('?source').replace(/\s*LIMIT\s+\d+$/i, '');
    const projection = /SELECT([\s\S]*?)WHERE/i.exec(query)?.[1];
    if (projection !== undefined && !projection.includes('?source')) query = query.replace(/SELECT/i, 'SELECT ?source');
    query = query.replace('{', `{ ${sources}`);

    const found = new Map<string, string[]>();
    for (const row of await this.query(query)) {
      const value = Object.entries(row).find(([name]) => name !== 'source')?.[1];
      if (!row.source || !value || value === 'None') continue;
      found.set(row.source, [...(found.get(row.source) ?? []), value]);
    }
    for (const id of ids) {
      const list = (found.get(id) ?? []).map((value) =>
        field.scalar && value.startsWith('literal:') ? (Literal.fromUrl(value).get() as string) : value,
      );
      if (field.collection) out.set(id, list);
      else if (list.length) out.set(id, list[0]);
      else if (field.relation) out.set(id, null);
    }
    return out;
  }

  /** The stored fields of each id, with relations as ids. */
  private async stored(shape: ReadShape, ids: string[], fields: ReadField[]): Promise<Map<string, Row>> {
    const unique = (list: ReadField[]) => [
      ...new Set(list.filter((f) => f.predicate && !f.getter).map((f) => iri(f.predicate))),
    ];
    // All forward predicates: those of the data of an instance give its time and its author.
    const forward = unique([...shape.fields.values()].filter((f) => !f.reverse));
    if (fields.some((f) => f.ordered)) forward.push(iri(COLLECTION_ORDER));
    const reverse = unique(fields.filter((f) => f.reverse));
    const current = this.where.dataset.current ? unique(fields.filter((f) => f.current)) : [];
    const local = this.where.dataset.sharedOnly ? [] : unique(fields.filter((f) => f.local));

    const { links: from, current: graph } = this.where.dataset;
    const branches = [
      forward.length &&
        `{ VALUES ?p { ${forward.join(' ')} } ` +
          from('?s ?p ?o . ?r rdf:reifies <<( ?s ?p ?o )>> ; ad4m:timestamp ?t ; ad4m:author ?author .') +
          ' BIND("f" AS ?side) }',
      reverse.length &&
        `{ VALUES ?p { ${reverse.join(' ')} } ` +
          from('?o ?p ?s . ?r rdf:reifies <<( ?o ?p ?s )>> ; ad4m:timestamp ?t .') +
          ' BIND("r" AS ?side) }',
      local.length &&
        `{ VALUES ?p { ${local.join(' ')} } GRAPH <${LOCAL_LINKS}> ` +
          '{ ?s ?p ?o . ?r rdf:reifies <<( ?s ?p ?o )>> ; ad4m:timestamp ?t ; ad4m:author ?author . }' +
          ' BIND("l" AS ?side) }',
      current.length && `{ VALUES ?p { ${current.join(' ')} } GRAPH ${graph} { ?s ?p ?o } BIND("c" AS ?side) }`,
    ].filter(Boolean);

    const links = new Map<string, SparqlRow[]>(ids.map((id) => [id, []]));
    if (branches.length) {
      const rows = await this.query(
        withPrefixes(
          `SELECT ?s ?p ?o ?side ?t ?author ?dt ?iri WHERE {\n  ${values('?s', ids)}\n  ` +
            `${branches.join('\n  UNION\n  ')}\n  BIND(DATATYPE(?o) AS ?dt)\n  BIND(isIRI(?o) AS ?iri)\n}`,
        ),
      );
      for (const row of rows) if (row.s) links.get(row.s)?.push(row);
    }

    // A relation that declares its target gives only the members that are of that class.
    const targeted = new Set(
      fields
        .filter((f) => !f.getter && memberClass(f))
        .map((f) => `${f.local ? 'l' : f.reverse ? 'r' : 'f'} ${f.predicate}`),
    );
    const types = await this.types([
      ...new Set(
        [...links.values()].flat().flatMap((row) => (targeted.has(`${row.side} ${row.p}`) ? [row.o ?? ''] : [])),
      ),
    ]);

    const computed = new Map<string, Map<string, unknown>>();
    for (const field of fields) {
      if (field.getter) computed.set(field.name, await this.computed(field, ids));
    }

    const timed = new Set(timedPredicates(shape));
    const out = new Map<string, Row>();
    for (const id of ids) {
      const mine = links.get(id)!.sort(byTime);
      const row: Row = { id };

      for (const field of fields) {
        if (field.getter) {
          const results = computed.get(field.name)!;
          if (results.has(id)) row[field.name] = results.get(id);
          continue;
        }
        const side = field.local ? 'l' : field.reverse ? 'r' : 'f';
        const own = mine.filter((l) => l.p === field.predicate && l.side === side);
        const winner = field.current ? mine.find((l) => l.p === field.predicate && l.side === 'c') : undefined;

        if (!field.relation) {
          const chosen = field.current && this.where.dataset.current ? winner : own[own.length - 1];
          if (!chosen) continue;
          let value = decode(chosen);
          if (field.resolveLanguage && isExpressionAddress(value)) value = await this.content(value);
          if ((field.resolveLanguage || field.transform) && value !== null) {
            value = evaluateNodeExpression(field.transform ?? DECODE_FILE, value);
          }
          row[field.name] = value;
          continue;
        }

        const cls = memberClass(field);
        const members = firstOfEach(own).filter((l) => !cls || types.get(l.o ?? '')?.has(cls));
        // A literal term in a relation with no target reads as its `literal:` URL.
        const member = (l: SparqlRow): unknown => {
          const value = decode(l);
          return !field.target && !field.scalar && l.iri !== 'true' ? Literal.from(value).toUrl() : value;
        };

        if (field.collection) {
          const entries = field.ordered
            ? mine
                .filter((l) => l.p === COLLECTION_ORDER)
                .map((l) => decode(l))
                .filter(isOrderEntry)
                .filter((entry: OrderEntry) => entry.predicate === field.predicate)
            : [];
          const byTarget = new Map(members.map((l) => [l.o ?? '', l]));
          const order = orderMembers(
            members.map((l) => ({ target: l.o ?? '', time: l.t ?? '' })),
            entries,
          );
          row[field.name] = order.map((o) => member(byTarget.get(o)!));
        } else {
          // A reverse to-one is the first instance that points here. A forward one is the winner.
          const chosen =
            members.find((l) => l.o === winner?.o) ?? (field.reverse ? members[0] : members[members.length - 1]);
          row[field.name] = chosen ? member(chosen) : null;
        }
      }

      const own = mine.filter((l) => l.side === 'f' && timed.has(l.p ?? ''));
      if (own.length) {
        // The instance starts with the link of its class marker. A class with no marker starts with
        // its earliest link. A `where` and an `order` use the same rule.
        const created = own.find((l) => l.p === shape.flag?.predicate) ?? own[0];
        row.author = created.author;
        row.createdAt = created.t;
        row.updatedAt = own[own.length - 1].t;
        row.timestamp = created.t;
      }
      out.set(id, row);
    }
    return out;
  }

  /** The ids that match, in the order of `sort`. */
  private async matching(
    shapes: ReadShape[],
    ids: string[],
    filter: Filter | undefined,
    sort: IncludeSpec['sort'],
    aggregates: Aggregation[],

  ): Promise<string[]> {
    if (!shapes.length || !ids.length) return [];
    const rows = await this.query(this.where.ids({ shapes, ids, filter, sort: sort ?? [], aggregates }));
    return rows.flatMap((row) => row.s ?? []);
  }

  /** The records of one relation include or projection, set on each row under `key`. */
  private async included(
    shape: ReadShape,
    rows: Map<string, Row>,
    raw: Map<string, Row>,
    key: string,
    spec: IncludeSpec,
  ): Promise<void> {
    const relation = spec.over ?? key;
    const field = fieldOfShape(shape, relation);
    if (!field?.relation) {
      // A projection over a relation that the class does not have finds nothing.
      if (spec.over) for (const row of rows.values()) row[key] = spec.first ? null : [];
      return;
    }
    const parents = [...rows.keys()].map((id) => [id, strings(raw.get(id)![relation])] as const);
    const all = [...new Set(parents.flatMap(([, members]) => members))];
    const target = field.target?.();
    // The members of an abstract class are instances of the classes that implement it.
    const polymorphic = !target || target.abstract || (spec.polymorphic ?? field.polymorphic);
    const prefer = spec.preferClasses ?? field.preferred?.() ?? [];
    const classified = polymorphic ? await this.classify(all, prefer) : undefined;
    // An abstract class gives the field names of its implementers.
    const views = new Map(
      target?.abstract && all.length ? this.catalog.shapesOf(target.model).map((view) => [view.classIri, view]) : [],
    );
    const classOf = (member: string): ReadShape | undefined => {
      if (!classified) return target;
      const found = classified.get(member);
      return found ? (views.get(found.classIri) ?? found) : target?.abstract ? undefined : target;
    };

    let known: Map<string, number> | undefined;
    if (spec.filter || spec.sort?.length) {
      const classes = all.flatMap((member) => classOf(member) ?? []);
      const shapes = classified ? declaring(classes, spec.filter) : [target!];
      const found = await this.matching(shapes, all, spec.filter, spec.sort, spec.aggregate ?? []);
      known = new Map(found.map((id, at) => [id, at]));
    }
    const page = spec.page && { limit: spec.page.limit, offset: spec.page.offset ?? 0 };
    const chosen = new Map<string, string[]>();
    for (const [id, members] of parents) {
      let list = members;
      if (spec.filter) list = list.filter((m) => known!.has(m));
      if (spec.sort?.length) list = [...list].sort((a, b) => (known!.get(a) ?? Infinity) - (known!.get(b) ?? Infinity));
      if (page) list = list.slice(page.offset, page.limit === undefined ? undefined : page.offset + page.limit);
      chosen.set(id, list);
    }

    const single = spec.first === true || (!spec.over && !field.collection);
    const set = (value: (member: string) => unknown) => {
      for (const [id, list] of chosen) {
        rows.get(id)![key] = single ? (list.length ? value(list[0]) : null) : list.map(value);
      }
    };
    if (spec.ids) return set((member) => member);

    const groups = new Map<ReadShape, string[]>();
    for (const member of new Set([...chosen.values()].flat())) {
      const of = classOf(member);
      if (of) groups.set(of, [...(groups.get(of) ?? []), member]);
    }
    const records = new Map<string, Row>();
    for (const [of, members] of groups) {
      // A relation that the class does not declare reads the plain values of its holder, not each
      // of its lists and files.
      const select =
        spec.select ??
        (shape.undeclared.has(relation)
          ? [
              ...UNIVERSAL,
              ...[...of.fields.values()]
                .filter((f) => !f.relation && !f.resolveLanguage && !f.getter)
                .map((f) => f.name),
            ]
          : undefined);
      const read = await this.read(of, members, { select, include: spec.include, aggregate: spec.aggregate, links: spec.links });
      for (const [id, row] of read) records.set(id, classified ? { ...row, [SUBJECT_CLASS_KEY]: of.classIri } : row);
    }

    // A member that no registered class describes stays as its id.
    set((member) => records.get(member) ?? (shape.undeclared.has(relation) ? { id: member } : member));
  }

  /** The count of one aggregate, set on each row under its alias. */
  private async counted(shape: ReadShape, rows: Map<string, Row>, raw: Map<string, Row>, aggregate: Aggregation) {
    const { as, over, fn, filter, transitive } = aggregate;
    if (fn !== 'count') refuse(`the aggregate ${fn}`);
    const field = fieldOfShape(shape, over);
    if (!field?.relation) {
      for (const row of rows.values()) row[as] = null;
      return;
    }
    const ids = [...rows.keys()];

    // SPARQL counts a walk, and a filter over a relation that names the class of its members.
    if (field.target && !field.target().abstract ? filter || transitive : transitive && !filter) {
      const found = await this.query(this.where.counts(field, ids, filter, transitive === true));
      const counts = new Map(found.map((row) => [row.s, Number(row.n)]));
      for (const [id, row] of rows) row[as] = counts.get(id) ?? 0;
      return;
    }

    const members = new Map<string, string[]>(ids.map((id) => [id, strings(raw.get(id)![over])]));
    if (transitive) {
      for (const id of ids) members.set(id, []);
      const walked = await this.query(
        withPrefixes(
          `SELECT DISTINCT ?s ?m WHERE {\n  ${values('?s', ids)}\n  ${this.where.link(field, '?s', '?m', '+')}\n}`,
        ),
      );
      for (const { s, m } of walked) if (s && m) members.get(s)?.push(m);
    }
    // Members of more than one class: ask each class that declares the fields of the filter.
    let matched: Set<string> | undefined;
    if (filter) {
      const all = [...new Set([...members.values()].flat())];
      const classified = await this.classify(all);
      matched = new Set(await this.matching(declaring(classified.values(), filter), all, filter, [], []));
    }
    for (const [id, row] of rows) {
      const list = members.get(id)!;
      row[as] = matched ? list.filter((m) => matched.has(m)).length : list.length;
    }
  }

  /** The signed links of each row under `__links`, by the name that asked for them, oldest first. */
  private async linked(rows: Map<string, Row>, wanted: readonly WantedLinks[]): Promise<void> {
    for (const row of rows.values()) row.__links = Object.fromEntries(wanted.map(({ name }) => [name, [] as LinkRow[]]));
    const { links: from, sharedOnly } = this.where.dataset;
    const facts =
      '?s ?p ?o . ?r rdf:reifies <<( ?s ?p ?o )>> ; ad4m:timestamp ?t ; ad4m:author ?author . ' +
      'OPTIONAL { ?r ad4m:proofKey ?key } OPTIONAL { ?r ad4m:proofSignature ?signature } ' +
      'OPTIONAL { ?r ad4m:proofAnchor ?anchor } OPTIONAL { ?r ad4m:proofValid ?valid } ' +
      'OPTIONAL { ?r ad4m:person ?person } OPTIONAL { ?r ad4m:wireTarget ?wire } ' +
      'OPTIONAL { ?r ad4m:wireTimestamp ?at }';
    const branch = (local: boolean, graph: (pattern: string) => string): string | undefined => {
      const predicates = [...new Set(wanted.filter((w) => w.local === local).map((w) => w.predicate))];
      return predicates.length ? `{ ${values('?p', predicates)} ${graph(facts)} }` : undefined;
    };
    // A `local: true` predicate counts only the Local links, so a link of a peer is not a row.
    const branches = [
      branch(false, from),
      sharedOnly ? undefined : branch(true, (inner) => `GRAPH <${LOCAL_LINKS}> { ${inner} }`),
    ].filter(Boolean);
    if (!branches.length) return;
    const found = await this.query(
      withPrefixes(
        `SELECT ?s ?p ?o ?iri ?wire ?t ?at ?author ?key ?signature ?anchor ?valid ?person ?shared WHERE {\n  ` +
          `${values('?s', [...rows.keys()])}\n  ${branches.join('\n  UNION\n  ')}\n  ` +
          `BIND(EXISTS { GRAPH <${SHARED_LINKS}> { ?s ?p ?o } } AS ?shared)\n  BIND(isIRI(?o) AS ?iri)\n}`,
      ),
    );
    for (const link of found.sort(byTime)) {
      const byName = rows.get(link.s ?? '')?.__links as Record<string, LinkRow[]> | undefined;
      if (!byName) continue;
      for (const { name, predicate } of wanted) {
        if (predicate !== link.p) continue;
        const valid = link.valid === 'true';
        byName[name].push({
          author: link.author ?? '',
          timestamp: link.at ?? link.t ?? '',
          data: {
            source: link.s!,
            predicate,
            target: link.wire ?? (link.iri === 'true' ? link.o! : Literal.from(decode(link)).toUrl()),
          },
          proof: {
            key: link.key ?? '',
            signature: link.signature ?? '',
            valid,
            invalid: !valid,
            // A part of the signed bytes: a signature does not verify without it.
            ...(link.anchor ? { anchor: Number(link.anchor) } : {}),
          },
          ...(valid && link.person ? { person: link.person } : {}),
          status: link.shared === 'true' ? 'SHARED' : 'LOCAL',
        });
      }
    }
  }

  /** The row of each id, read as `shape`. */
  async read(shape: ReadShape, ids: string[], spec: RowSpec): Promise<Map<string, Row>> {
    // Before the first query, so that a wrong key fails when no instance matches too.
    const links = linkNames(shape, spec.links ?? []);
    if (!ids.length) return new Map();
    const includes = Object.entries(spec.include ?? {}).map(([key, include]): [string, IncludeSpec] => [
      key,
      include === true ? {} : include,
    ]);
    const aggregates = spec.aggregate ?? [];
    // An include and a count need the ids of their relation, whatever `select` says.
    const names = new Set([
      ...(spec.select ?? shape.fields.keys()),
      ...includes.map(([key, include]) => include.over ?? key),
      ...aggregates.map((a) => a.over),
    ]);
    const fields = [...names].flatMap((name) => fieldOfShape(shape, name) ?? []);

    const rows = await this.stored(shape, ids, fields);
    if (links.length) await this.linked(rows, links);
    const raw = new Map([...rows].map(([id, row]) => [id, { ...row }]));
    for (const [key, include] of includes) await this.included(shape, rows, raw, key, include);
    for (const aggregate of aggregates) await this.counted(shape, rows, raw, aggregate);

    if (spec.select) {
      const named = [...spec.select, ...includes.map(([key]) => key), ...aggregates.map((a) => a.as)];
      const keep = new Set(['id', '__links', ...named]);
      for (const row of rows.values()) {
        for (const name of Object.keys(row)) if (!keep.has(name)) delete row[name];
      }
    }
    return rows;
  }
}
