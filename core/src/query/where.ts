/**
 * The id query: which instances a read answers with, in which order.
 *
 * The query asks the dataset that ADAM gives to `querySparql`. The default graph holds only the links
 * that the caller can see and whose proof is valid, so the query needs no guard of its own. ADAM keeps
 * one `?s a <Class>` in a derived graph for each instance, and the winning value of each single-valued
 * field in another.
 *
 * A comparison asks about the values that a field has: an absent value (no link, or an empty string)
 * matches no comparison. So each comparison is an `EXISTS` over the values of the field.
 *
 * A page in time order and a count have the shapes that the ordered index of the executor answers.
 * That index takes a query with no `FILTER`, `VALUES` or `UNION` in the pattern of its members.
 */
import type { Aggregation, AuthorTest, Filter, Op, ReadQuery, Scalar, SortKey, Walk } from './ir';
import { fieldOfShape, memberClass, timedPredicates, type ReadField, type ReadShape } from './shape';
import { dateTime, iri, isIriText, number, LOCAL_LINKS, refuse, SHARED_LINKS, text, values, withPrefixes } from './terms';

/** The graphs that a read asks. */
export interface Dataset {
  types: string;
  /** The graph of the winning values. None when the winner of the read's links is not kept. */
  current?: string;
  /** A pattern of links, in the graph of the links that the read can use. */
  links: (pattern: string) => string;
  /** The read can use the Shared links only, so a getter cannot run. */
  sharedOnly: boolean;
}

/**
 * A perspective that has more than one owner gives a caller only the Shared links of the derived
 * graphs that hold Shared evidence. A `shared` read asks those graphs and the Shared links. A `local`
 * read asks the Local links, and takes the last of them as the value of a field. Membership of a
 * class comes from links of both statuses then.
 */
export function datasetOf(perspective: { owners?: readonly string[] }, linkStatus?: 'shared' | 'local'): Dataset {
  const shared = linkStatus === 'shared' || (perspective.owners?.length ?? 0) > 1;
  const graph = linkStatus === 'shared' ? SHARED_LINKS : linkStatus === 'local' ? LOCAL_LINKS : undefined;
  const current = shared ? 'derived:current-shared' : 'derived:current';
  return {
    types: shared ? 'derived:shared' : 'derived:all',
    ...(linkStatus === 'local' ? {} : { current }),
    links: graph ? (pattern) => `GRAPH <${graph}> { ${pattern} }` : (pattern) => pattern,
    sharedOnly: linkStatus === 'shared',
  };
}

export interface IdQuery {
  /** The classes whose instances are read. One instance of two of them is the first one. */
  shapes: ReadShape[];
  /** Read only these instances. */
  ids?: readonly string[];
  walk?: Walk;
  filter?: Filter;
  sort: SortKey[];
  aggregates: Aggregation[];
  limit?: number;
  offset?: number;
  /** Read only the instances that come after this place in time order. */
  after?: Cursor;
}

/** The place of one instance in time order. */
export interface Cursor {
  time: string;
  id: string;
}

/** The names that stand for the time and author of an instance when no field has the name. */
const TIME_FIELDS = new Set(['createdAt', 'updatedAt', 'author', 'timestamp']);

const FULL_DATE_TIME = /^\d{4}-\d{2}-\d{2}T[\d:.]+(Z|[+-]\d{2}:\d{2})$/;

/**
 * ADAM's function that gives the `data` of a signed value, and each other literal as text. A field
 * with a `resolveLanguage` holds such values, so a comparison and a sort ask about the data. An
 * address of content in a language stays as it is.
 */
const EXPRESSION_DATA = '<ad4m://fn/expression_data>';

const SIGNS = { lt: '<', lte: '<=', gt: '>', gte: '>=' } as const;
const TEXT_FUNCTIONS = { contains: 'CONTAINS', startsWith: 'STRSTARTS', endsWith: 'STRENDS' } as const;

type Leaf = Extract<Filter, { field: string }>;

const any = (tests: string[]): string => (tests.length ? `(${tests.join(' || ')})` : 'false');

/** The test of the author `?a` of a link. */
function authorTest(a: string, author: AuthorTest): string {
  const list = (dids: string[]) => dids.map(text).join(', ');
  const tests = [
    author.in ? `STR(${a}) IN (${list(author.in)})` : undefined,
    author.notIn ? `STR(${a}) NOT IN (${list(author.notIn)})` : undefined,
    author.contains !== undefined ? `CONTAINS(STR(${a}), ${text(author.contains)})` : undefined,
  ].filter(Boolean);
  return tests.length ? tests.join(' && ') : 'true';
}

/** The predicates whose links give an instance its time and author. */
/** Whether one link pattern can walk the edges of `walk`. Otherwise the read walks them step by step. */
export const isPath = (walk: Walk): boolean => walk.edges.length === 1 && !walk.edges[0].holder;

export class WhereCompiler {
  private counter = 0;

  constructor(readonly dataset: Dataset) {}

  private fresh(base: string): string {
    return `?_${base}${this.counter++}`;
  }

  private targetOf(field: ReadField): ReadShape {
    return field.target?.() ?? refuse(`a filtered count over ${field.name}, which names no target class`);
  }

  /** The pattern that binds `o` to each value of `field` on `s`. */
  link(field: ReadField, s: string, o: string, path: '' | '+' = '', author?: AuthorTest): string {
    const predicate = `${iri(field.predicate)}${path}`;
    const [from, to] = field.reverse ? [o, s] : [s, o];
    // A shared read has no Local link.
    if (field.local && this.dataset.sharedOnly) return 'FILTER(false)';
    const links = field.local ? (inner: string) => `GRAPH <${LOCAL_LINKS}> { ${inner} }` : this.dataset.links;
    let pattern: string;
    if (author) {
      // The author is a fact of one link, so a current value and a path have none.
      if (path) return refuse(`an author test on a walk over ${field.name}`);
      const reifier = this.fresh('r');
      const a = this.fresh('a');
      pattern = links(
        `${from} ${predicate} ${to} . ${reifier} rdf:reifies <<( ${from} ${predicate} ${to} )>> ; ad4m:author ${a} .`,
      );
      pattern += ` FILTER(${authorTest(a, author)})`;
    } else if (this.dataset.current && field.current && !field.reverse && !path) {
      pattern = `GRAPH ${this.dataset.current} { ${from} ${predicate} ${to} }`;
    } else {
      pattern = links(`${from} ${predicate} ${to} .`);
    }
    const target = memberClass(field);
    return target ? `${pattern} GRAPH ${this.dataset.types} { ${o} a ${iri(target)} }` : pattern;
  }

  /** The pattern that binds `s` to each instance of the class. */
  member(shape: ReadShape, s: string): string {
    const member = shape.member;
    if (member.by === 'type') return `GRAPH ${this.dataset.types} { ${s} a ${iri(shape.classIri)} }`;
    const object = this.fresh('o');
    if (member.by === 'link') return this.dataset.links(`${s} ${iri(member.predicate)} ${object} .`);
    if (!member.predicates.length) return refuse(`${shape.name} has no flag and no predicate`);
    const predicate = this.fresh('p');
    return `${values(predicate, member.predicates)} ${this.dataset.links(`${s} ${predicate} ${object} .`)}`;
  }

  /**
   * The links that give an instance its times, with `t` bound to the time of each. The class marker is
   * written when the instance is made, so for the time of creation it is enough on its own.
   */
  private timed(shape: ReadShape, s: string, t: string, creation: boolean, author?: string): string {
    const reifier = this.fresh('r');
    let object = this.fresh('o');
    let predicate: string;
    let choose = '';
    if (creation && shape.flag) {
      predicate = iri(shape.flag.predicate);
      if (shape.flag.value) object = iri(shape.flag.value);
    } else if (creation && shape.probe) {
      predicate = iri(shape.probe);
    } else {
      predicate = this.fresh('p');
      choose = `${values(predicate, timedPredicates(shape))} `;
    }
    const by = author ? ` ; ad4m:author ${author}` : '';
    return (
      choose +
      this.dataset.links(
        `${s} ${predicate} ${object} . ` +
          `${reifier} rdf:reifies <<( ${s} ${predicate} ${object} )>> ; ad4m:timestamp ${t}${by} .`,
      )
    );
  }

  /** Binds `v` to the creation time, the last change time or the creator of `s`. */
  private provenance(shape: ReadShape, s: string, v: string, name: string): string {
    const creation = name !== 'updatedAt';
    const time = name === 'author' ? this.fresh('t') : v;
    const other = this.fresh('t');
    const past = creation ? '<' : '>';
    return (
      `${this.timed(shape, s, time, creation, name === 'author' ? v : undefined)} ` +
      `FILTER NOT EXISTS { ${this.timed(shape, s, other, creation)} FILTER(${other} ${past} ${time}) }`
    );
  }

  private equals(v: string, value: Scalar, time: boolean, asText: boolean): string {
    // The data of a signed value has no datatype.
    if (asText) return `STR(${v}) = ${text(String(value))}`;
    if (time && (typeof value === 'number' || (typeof value === 'string' && FULL_DATE_TIME.test(value)))) {
      return `${v} = ${dateTime(new Date(value).toISOString())}`;
    }
    if (typeof value === 'string')
      return `((isIRI(${v}) || DATATYPE(${v}) = xsd:string) && STR(${v}) = ${text(value)})`;
    if (typeof value === 'number') return `(isNumeric(${v}) && ${v} = ${number(value)})`;
    return `(DATATYPE(${v}) = xsd:boolean && STR(${v}) = "${String(value)}")`;
  }

  /** The test of one value against an operator that compares it with something. */
  private test(v: string, leaf: Leaf, value: Scalar, time: boolean, asText = false): string {
    const op: Op = leaf.op;
    switch (op) {
      case 'eq':
      case 'ne':
      case 'in':
      case 'nin':
        return this.equals(v, value, time, asText);
      case 'lt':
      case 'lte':
      case 'gt':
      case 'gte': {
        const sign = SIGNS[op];
        if (time && (typeof value === 'number' || (typeof value === 'string' && FULL_DATE_TIME.test(value)))) {
          return `${v} ${sign} ${dateTime(new Date(value).toISOString())}`;
        }
        if (time) return `STR(${v}) ${sign} ${text(String(value))}`;
        if (typeof value === 'string') return `(DATATYPE(${v}) = xsd:string && STR(${v}) ${sign} ${text(value)})`;
        if (typeof value === 'number') {
          // A text that is not a number makes the cast fail, so it matches nothing.
          return asText
            ? `xsd:double(STR(${v})) ${sign} ${number(value)}`
            : `(isNumeric(${v}) && ${v} ${sign} ${number(value)})`;
        }
        return 'false';
      }
      case 'contains':
      case 'startsWith':
      case 'endsWith': {
        const needle = String(value);
        const [a, b] =
          leaf.caseSensitive === true ? [`STR(${v})`, text(needle)] : [`LCASE(STR(${v}))`, text(needle.toLowerCase())];
        // A JSON object has no text to search. A list is searched in its stored form.
        const object = `isLiteral(${v}) && DATATYPE(${v}) = rdf:JSON && STRSTARTS(STR(${v}), "{")`;
        return `(!(${object}) && ${TEXT_FUNCTIONS[op]}(${a}, ${b}))`;
      }
      default:
        return refuse(`the operator ${op}`);
    }
  }

  private idLeaf(s: string, leaf: Leaf): string {
    const list = Array.isArray(leaf.value) ? leaf.value : [leaf.value];
    const equal = any(
      list
        .filter((x): x is string => typeof x === 'string')
        .map((x) => (isIriText(x) ? `${s} = <${x}>` : `STR(${s}) = ${text(x)}`)),
    );
    switch (leaf.op) {
      case 'eq':
      case 'in':
        return equal;
      case 'ne':
      case 'nin':
        return `(!${equal})`;
      case 'exists':
        return leaf.value === false ? 'false' : 'true';
      case 'contains':
      case 'startsWith':
      case 'endsWith':
        return this.test(s, leaf, list[0], false);
      default:
        return `STR(${s}) ${SIGNS[leaf.op]} ${text(String(list[0]))}`;
    }
  }

  private leaf(shape: ReadShape, s: string, leaf: Leaf): string {
    const name = leaf.field;
    const field = fieldOfShape(shape, name);
    // A getter, an id and a time have no link that an author wrote. A field that the class does not
    // have is not an error: it is absent, as it is with no author test.
    if (leaf.author && (field ? field.getter : name === 'id' || TIME_FIELDS.has(name))) {
      return refuse(`an author test on ${shape.name}.${name}, which is not stored as links`);
    }
    if (name === 'id' && !field) return this.idLeaf(s, leaf);
    if (field?.getter) return refuse(`a comparison on ${shape.name}.${name}, which a getter computes`);
    const time = !field && TIME_FIELDS.has(name) && name !== 'author';
    const v = this.fresh('v');
    // A field that the class does not have is absent on each instance.
    let pattern = 'FILTER(false)';
    const asText = field?.resolveLanguage !== undefined;
    if (asText) {
      const stored = this.fresh('stored');
      pattern = `${this.link(field!, s, stored, '', leaf.author)} BIND(${EXPRESSION_DATA}(${stored}) AS ${v})`;
    } else if (field) pattern = this.link(field, s, v, '', leaf.author);
    else if (TIME_FIELDS.has(name)) pattern = this.provenance(shape, s, v, name);

    // A pattern with an author test ends in a FILTER, which a second FILTER can follow.
    const present = `EXISTS { ${pattern} FILTER(STR(${v}) != "") }`;
    const absent = `(!${present})`;
    // An empty string is an absent value, so it matches no comparison.
    const match = (list: Scalar[]): string =>
      list.length
        ? `EXISTS { ${pattern} FILTER(STR(${v}) != "" && ${any(list.map((x) => this.test(v, leaf, x, time, asText)))}) }`
        : 'false';

    const value = leaf.value;
    switch (leaf.op) {
      case 'exists':
        return value === false ? absent : present;
      case 'eq':
        return value === null ? absent : match([value as Scalar]);
      case 'ne':
        return value === null ? present : `(${present} && !${match([value as Scalar])})`;
      case 'in':
      case 'nin': {
        const list = Array.isArray(value) ? value : refuse(`the operator ${leaf.op} needs a list`);
        const known = list.filter((x) => x !== null);
        const orAbsent = known.length < list.length ? [absent] : [];
        return leaf.op === 'in' ? any([match(known), ...orAbsent]) : `(${present} && !${match(known)})`;
      }
      default:
        return value === null ? 'false' : match([value as Scalar]);
    }
  }

  /** The SPARQL boolean expression that says whether `s` matches `filter`. */
  filter(shape: ReadShape, s: string, filter: Filter): string {
    if ('and' in filter) {
      return filter.and.length ? `(${filter.and.map((f) => this.filter(shape, s, f)).join(' && ')})` : 'true';
    }
    if ('or' in filter) return any(filter.or.map((f) => this.filter(shape, s, f)));
    if ('not' in filter) return `(!${this.filter(shape, s, filter.not)})`;
    if ('rel' in filter) {
      const field = fieldOfShape(shape, filter.rel);
      if (!field) return filter.op === 'none' ? 'true' : 'false';
      if (!field.relation) return refuse(`${shape.name}.${filter.rel} is not a relation`);
      if (field.getter) return refuse(`a quantifier on ${shape.name}.${filter.rel}, which a getter computes`);
      const member = this.fresh('m');
      let inner = '';
      if (filter.where) {
        const target =
          field.target?.() ?? refuse(`a nested where over ${shape.name}.${filter.rel}, which names no target class`);
        inner = ` FILTER(${this.filter(target, member, filter.where)})`;
      }
      const exists = `EXISTS { ${this.link(field, s, member, '', filter.author)}${inner} }`;
      return filter.op === 'none' ? `(!${exists})` : exists;
    }
    return this.leaf(shape, s, filter);
  }

  /** The patterns, the aggregate and the order term of one sort key. */
  private sortKey(
    shape: ReadShape,
    sort: SortKey,
    i: number,
    aggregates: Aggregation[],
  ): { pattern: string; select: string; order: string } {
    const dir = sort.dir === 'desc' ? 'DESC' : 'ASC';
    if (sort.by === 'id') return { pattern: '', select: '', order: `${dir}(?s)` };
    const v = `?_s${i}`;
    const key = `?_k${i}`;
    const best = sort.dir === 'desc' ? 'MAX' : 'MIN';
    // An absent value sorts last in each direction, unless the key asks for it first.
    const [present, absent] = sort.nulls === 'first' ? [1, 0] : [0, 1];
    const order = `ASC(IF(BOUND(${key}) && STR(${key}) != "", ${present}, ${absent})) ${dir}(${key})`;

    const aggregate = aggregates.find((a) => a.as === sort.by);
    if (aggregate) {
      if (aggregate.fn !== 'count') return refuse(`the aggregate ${aggregate.fn}`);
      const field = fieldOfShape(shape, aggregate.over);
      let pattern = '';
      if (field) {
        const test = aggregate.filter ? ` FILTER(${this.filter(this.targetOf(field), v, aggregate.filter)})` : '';
        pattern = `OPTIONAL { ${this.link(field, '?s', v, aggregate.transitive ? '+' : '')}${test} }`;
      }
      return { pattern, select: `(COUNT(DISTINCT ${v}) AS ${key})`, order: `${dir}(${key})` };
    }

    const [first, ...rest] = sort.by.split('.');
    const field = fieldOfShape(shape, first);
    if (!field && TIME_FIELDS.has(first)) {
      const aggregateOf = first === 'updatedAt' ? 'MAX' : 'MIN';
      const found =
        first === 'author' ? this.provenance(shape, '?s', v, first) : this.timed(shape, '?s', v, first !== 'updatedAt');
      return { pattern: `OPTIONAL { ${found} }`, select: `(${aggregateOf}(${v}) AS ${key})`, order };
    }
    // A field that the class does not have is absent on each instance, so the key stays unbound.
    let pattern = '';
    if (field) {
      let at = field;
      let from = '?s';
      const steps: string[] = [];
      for (const [depth, name] of rest.entries()) {
        const target = at.target?.() ?? refuse(`a sort by ${sort.by} through a relation that names no target class`);
        const hop = `?_h${i}_${depth}`;
        steps.push(this.link(at, from, hop));
        from = hop;
        const next = fieldOfShape(target, name);
        if (!next) return { pattern: '', select: `(SAMPLE(${v}) AS ${key})`, order };
        at = next;
      }
      if (at.getter) return refuse(`a sort by ${sort.by}, which a getter computes`);
      if (at.resolveLanguage === undefined) steps.push(this.link(at, from, v));
      else {
        const stored = this.fresh('stored');
        const data = this.fresh('data');
        // Numbers sort as numbers and times as times, as in ADAM.
        steps.push(
          this.link(at, from, stored),
          `BIND(STR(${EXPRESSION_DATA}(${stored})) AS ${data}) ` +
            `BIND(COALESCE(xsd:double(${data}), xsd:dateTime(${data}), ${data}) AS ${v})`,
        );
      }
      pattern = `OPTIONAL { ${steps.join(' ')} }`;
    }
    return { pattern, select: `(${best}(${v}) AS ${key})`, order };
  }

  /** The pattern that binds `?s` to each instance one step from `from`, or any number when `transitive`. */
  private step(walk: Walk, from: string): string {
    const path = walk.transitive && !walk.levels && walk.maxDepth === undefined && isPath(walk) ? '+' : '';
    const branches = walk.edges.map((edge) => {
      const predicate = `${iri(edge.predicate)}${path}`;
      const link = this.dataset.links(walk.inbound ? `?s ${predicate} ${from} .` : `${from} ${predicate} ?s .`);
      if (!edge.holder) return link;
      const holder = walk.inbound ? '?s' : from;
      return `GRAPH ${this.dataset.types} { ${holder} a ${iri(edge.holder)} } ${link}`;
    });
    return branches.length === 1 ? branches[0] : `{ ${branches.join(' } UNION { ')} }`;
  }

  /** The pattern of the walk, from its anchors or from `anchorVariable`. */
  private walkPattern(walk: Walk, anchorVariable?: string): string[] {
    if (anchorVariable) return [this.step(walk, anchorVariable)];
    // One constant anchor keeps the shape that the ordered index answers.
    if (walk.ids.length === 1) return [this.step(walk, iri(walk.ids[0]))];
    return [values('?_a', walk.ids), this.step(walk, '?_a')];
  }

  /**
   * The parts of the id query. `anchorVariable` names the anchor of each row, for a read that keeps a
   * number of rows for each anchor.
   */
  private parts(query: IdQuery, anchorVariable?: string, exclude: readonly string[] = []) {
    // The newest or oldest instances of one class, in the form that an ordered index can answer: the
    // order is on the time of the class marker, or of the first required field.
    const only = query.sort.length === 1 ? query.sort[0] : undefined;
    const byTime =
      only?.by === 'createdAt' &&
      only.nulls === undefined &&
      query.shapes.every((shape) => (shape.flag || shape.probe) && !shape.fields.has('createdAt'));
    if (query.after && !byTime) refuse('a cursor with an order that is not the time of creation');

    const selects = new Set<string>();
    const orders: string[] = [];
    let having = '';
    const branches = query.shapes.map((shape, rank) => {
      const lines: string[] = [];
      if (query.ids) lines.push(values('?s', query.ids));
      lines.push(this.member(shape, '?s'));
      if (query.walk) lines.push(...this.walkPattern(query.walk, anchorVariable));
      // A walk to any depth does not answer its own anchors, also when a cycle reaches one.
      const without = query.walk?.transitive ? [...exclude, ...query.walk.ids] : exclude;
      if (without.length) lines.push(`FILTER(?s NOT IN (${without.map(iri).join(', ')}))`);
      if (byTime) {
        lines.push(this.timed(shape, '?s', '?t', true));
        selects.add('(MIN(?t) AS ?c)');
        if (rank === 0) orders.push(only.dir === 'desc' ? 'DESC(?c)' : 'ASC(?c)');
        if (query.after) {
          const sign = only.dir === 'desc' ? '<' : '>';
          const time = dateTime(query.after.time);
          having =
            `HAVING(MIN(?t) ${sign} ${time} || ` +
            `(MIN(?t) = ${time} && STR(?s) > ${text(query.after.id)}))\n`;
        }
      } else {
        for (const [i, sort] of query.sort.entries()) {
          const key = this.sortKey(shape, sort, i, query.aggregates);
          if (key.pattern) lines.push(key.pattern);
          if (key.select) selects.add(key.select);
          if (rank === 0) orders.push(key.order);
        }
      }
      if (query.filter) lines.push(`FILTER(${this.filter(shape, '?s', query.filter)})`);
      if (query.shapes.length > 1) lines.push(`BIND(${rank} AS ?_rank)`);
      return lines.join('\n  ');
    });
    if (query.shapes.length > 1) selects.add('(MIN(?_rank) AS ?_class)');
    return {
      select: [...selects].join(' '),
      where: branches.length === 1 ? branches[0] : branches.map((b) => `{ ${b} }`).join('\n  UNION\n  '),
      having,
      // The instance id breaks each tie, so a page is stable.
      order: [...orders, 'ASC(?s)'].join(' '),
    };
  }

  /** The query that gives the ids of a read, in order, as `?s`. With several classes, `?_class` too. */
  ids(query: IdQuery): string {
    const { select, where, having, order } = this.parts(query);
    const page =
      (query.limit !== undefined ? ` LIMIT ${number(query.limit)}` : '') +
      (query.offset ? ` OFFSET ${number(query.offset)}` : '');
    return withPrefixes(`SELECT ?s ${select} WHERE {\n  ${where}\n}\nGROUP BY ?s\n${having}ORDER BY ${order}${page}`);
  }

  /** The query that gives the number of instances of a read, as `?n`. */
  total(query: IdQuery): string {
    const { where } = this.parts({ ...query, sort: [], after: undefined });
    return withPrefixes(`SELECT (COUNT(DISTINCT ?s) AS ?n) WHERE {\n  ${where}\n}`);
  }

  /**
   * The ids that each anchor has, at most `limit` for each: `?_a` is the anchor, `?s` the instance.
   * `LATERAL` runs the query of one anchor for each anchor. `exclude` names instances not to answer.
   */
  perAnchor(query: IdQuery & { walk: Walk }, limit: number, exclude: readonly string[] = []): string {
    const { select, where, order } = this.parts(query, '?_a', exclude);
    return withPrefixes(
      `SELECT ?_a ?s ${query.shapes.length > 1 ? '?_class' : ''} WHERE {\n` +
        `  ${values('?_a', query.walk.ids)}\n` +
        `  LATERAL {\n  SELECT ?_a ?s ${select} WHERE {\n  ${where}\n  }\n` +
        `  GROUP BY ?_a ?s\n  ORDER BY ${order}\n  LIMIT ${number(limit)}\n  }\n}`,
    );
  }

  /** The nodes one step from each of `walk.ids`, of any class: `?_a` is the anchor, `?s` the node. */
  steps(walk: Walk): string {
    const step = this.step({ ...walk, transitive: false }, '?_a');
    return withPrefixes(`SELECT DISTINCT ?_a ?s WHERE {\n  ${values('?_a', walk.ids)}\n  ${step}\n}`);
  }

  /** The number of instances that each of `ids` reaches through `field`, at any depth when `transitive`. */
  counts(field: ReadField, ids: readonly string[], filter: Filter | undefined, transitive: boolean): string {
    const test = filter ? ` FILTER(${this.filter(this.targetOf(field), '?m', filter)})` : '';
    return withPrefixes(
      `SELECT ?s (COUNT(DISTINCT ?m) AS ?n) WHERE {\n  ${values('?s', ids)}\n  ` +
        `${this.link(field, '?s', '?m', transitive ? '+' : '')}${test}\n}\nGROUP BY ?s`,
    );
  }
}
