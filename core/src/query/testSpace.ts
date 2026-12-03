/**
 * Test support: an in-process SPARQL store with the layout and the dataset rules of ADAM.
 *
 * - The default graph holds the admitted links only: the links with a valid proof.
 * - `ad4m://graph/shared` and `ad4m://graph/local` hold the admitted links of one status.
 * - Each admitted link has a reifier with typed facts: the author is an IRI, the time is an
 *   `xsd:dateTime` and the proof verdict is an `xsd:boolean`.
 * - `ad4m://derived/all` and `…/shared` hold one `?s a <Class>` for each instance.
 * - `ad4m://derived/current` and `…/current-shared` hold the latest value of each subject and predicate.
 * - A live query runs again after each write, and reports when its answer changes.
 * - `ad4m://fn/expression_data` gives the `data` of a signed value. The npm Oxigraph cannot register
 *   a function, so the store writes the same rule into the query in standard SPARQL.
 *
 * The build does not include this file.
 */
import { Store } from 'oxigraph';
import { getPropertiesMetadata, getRelationsMetadata } from '../model/decorators';
import type { PerspectiveProxy } from '../perspectives/PerspectiveProxy';
import type { ModelClass } from './shape';
import { LOCAL_LINKS, PREFIXES, RDF_JSON, SHARED_LINKS, xsd } from './terms';

export const AGENT = 'did:test:somebody';
export const OTHER = 'did:test:other';

/** A value as the term ADAM stores it: text, a number, a boolean or JSON. */
export function term(value: unknown): string {
  if (typeof value === 'number') return `"${value}"^^<${xsd(Number.isInteger(value) ? 'integer' : 'decimal')}>`;
  if (typeof value === 'boolean') return `"${value}"^^<${xsd('boolean')}>`;
  if (typeof value === 'string') return JSON.stringify(value);
  return `${JSON.stringify(JSON.stringify(value))}^^<${RDF_JSON}>`;
}

/** The `data` that a literal term holds as a signed value or other JSON envelope. */
function envelopeData(literal: string): string | undefined {
  if (!literal.startsWith('"')) return undefined;
  try {
    const lexical = JSON.parse(literal.slice(0, literal.lastIndexOf('"') + 1)) as string;
    const { data } = JSON.parse(lexical) as { data?: unknown };
    return data === undefined ? undefined : typeof data === 'string' ? data : JSON.stringify(data);
  } catch {
    return undefined;
  }
}

export interface TestLink {
  s: string;
  p: string;
  /** The object, as a SPARQL term. */
  o: string;
  author: string;
  time: number;
  status: 'Shared' | 'Local';
  valid: boolean;
  /** The anchor of the proof, and the person that ADAM derives for the signing key. */
  anchor?: number;
  person?: string;
}

/** A space: its links, the store that ADAM would build from them, and the live queries on it. */
export function space(options: { owners?: string[] } = {}) {
  const links: TestLink[] = [];
  const types = new Map<string, Set<string>>();
  const queries: string[] = [];
  const live = new Set<{ query: string; last: string; listeners: Set<(s: never) => void> }>();
  let tick = 0;
  let built: Store | undefined;

  const link = (s: string, p: string, o: string, facts: Partial<TestLink> = {}) => {
    built = undefined;
    links.push({ s, p, o, author: AGENT, status: 'Shared', valid: true, time: tick++, ...facts });
  };

  const store = (): Store => {
    if (built) return built;
    const plain: string[] = [];
    const quads: string[] = [];
    const current = { all: new Map<string, TestLink>(), shared: new Map<string, TestLink>() };
    links.forEach((l, i) => {
      if (!l.valid) return;
      const triple = `<${l.s}> <${l.p}> ${l.o}`;
      const reifier = `<urn:reifier:${i}>`;
      const time = new Date(Date.UTC(2026, 0, 1, 0, 0, l.time)).toISOString();
      const facts = [
        `${triple} .`,
        `${reifier} <${PREFIXES.rdf}reifies> <<( ${triple} )>> ; <${PREFIXES.ad4m}author> <${l.author}> ; ` +
          `<${PREFIXES.ad4m}timestamp> "${time}"^^<${xsd('dateTime')}> ; ` +
          `<${PREFIXES.ad4m}proofValid> "true"^^<${xsd('boolean')}> ; <${PREFIXES.ad4m}status> "${l.status}" ; ` +
          `<${PREFIXES.ad4m}proofKey> "${l.author}#key" ; <${PREFIXES.ad4m}proofSignature> "signature-${i}" ` +
          (l.anchor === undefined ? '' : `; <${PREFIXES.ad4m}proofAnchor> "${l.anchor}" `) +
          (l.person === undefined ? '' : `; <${PREFIXES.ad4m}person> <${l.person}> `) +
          '.',
      ];
      plain.push(...facts);
      quads.push(`GRAPH <${l.status === 'Shared' ? SHARED_LINKS : LOCAL_LINKS}> { ${facts.join(' ')} }`);
      current.all.set(`${l.s} ${l.p}`, l);
      if (l.status === 'Shared') current.shared.set(`${l.s} ${l.p}`, l);
    });
    for (const [graph, held] of [
      ['current', current.all],
      ['current-shared', current.shared],
    ] as const) {
      for (const l of held.values()) quads.push(`GRAPH <${PREFIXES.derived}${graph}> { <${l.s}> <${l.p}> ${l.o} }`);
    }
    for (const [id, classes] of types) {
      for (const classIri of classes) {
        for (const graph of ['all', 'shared']) {
          quads.push(`GRAPH <${PREFIXES.derived}${graph}> { <${id}> a <${classIri}> }`);
        }
      }
    }
    built = new Store();
    built.update(`INSERT DATA { ${plain.join('\n')} ${quads.join('\n')} }`);
    return built;
  };

  const withExpressionData = (query: string): string =>
    query.replace(/<ad4m:\/\/fn\/expression_data>\((\?\w+)\)/g, (_, v: string) =>
      [...new Set(links.map((l) => l.o))].reduce((otherwise, literal) => {
        const data = envelopeData(literal);
        return data === undefined ? otherwise : `IF(sameTerm(${v}, ${literal}), ${JSON.stringify(data)}, ${otherwise})`;
      }, `IF(isLiteral(${v}), STR(${v}), ${v})`),
    );

  /** The answer of a SELECT, with each variable's lexical form. */
  const answer = (query: string): Array<Record<string, string>> =>
    (store().query(withExpressionData(query)) as Array<Map<string, { value: string }>>).map((solution) =>
      Object.fromEntries([...solution].map(([name, value]) => [name, value.value])),
    );

  /** Report each changed answer. `reopened` reports each answer, as a query does after a reconnect. */
  const publish = ({ reopened = false } = {}) => {
    for (const watched of live) {
      const now = JSON.stringify(answer(watched.query));
      if (now === watched.last && !reopened) continue;
      watched.last = now;
      for (const listener of watched.listeners) listener({ status: 'ready', initial: false } as never);
    }
  };

  const predicateOf = (model: ModelClass, field: string): string => {
    const found =
      getRelationsMetadata(model)[field]?.predicate ?? getPropertiesMetadata(model)[field]?.through ?? undefined;
    if (!found) throw new Error(`${model.name} has no field ${field}`);
    return found;
  };

  /** Put an id in the type index as an instance of a class. */
  const type = (model: ModelClass, id: string) => {
    built = undefined;
    types.set(id, (types.get(id) ?? new Set()).add(model.queriedAs()));
  };

  /** Write an instance of a class: its type, its flags, and one link for each value. A second call
   * with the same id adds the class to the instance. */
  const create = (model: ModelClass, id: string, fields: Record<string, unknown> = {}, facts: Partial<TestLink> = {}) => {
    type(model, id);
    for (const property of Object.values(getPropertiesMetadata(model))) {
      if (property.flag) link(id, property.through, `<${property.initial}>`, facts);
    }
    const relations = getRelationsMetadata(model);
    for (const [field, value] of Object.entries(fields)) {
      if (value === undefined || value === null) continue;
      const relation = relations[field];
      for (const one of relation && Array.isArray(value) ? value : [value]) {
        link(id, predicateOf(model, field), relation ? `<${one as string}>` : term(one), facts);
      }
    }
  };

  const remove = (matches: (l: TestLink) => boolean) => {
    built = undefined;
    for (let i = links.length - 1; i >= 0; i--) if (matches(links[i])) links.splice(i, 1);
  };

  /** Remove an instance and each link to it. */
  const destroy = (id: string) => {
    types.delete(id);
    remove((l) => l.s === id || l.o === `<${id}>`);
  };

  const perspective = {
    uuid: 'test-space',
    ...(options.owners ? { owners: options.owners } : {}),
    async querySparql<T>(query: string): Promise<T> {
      queries.push(query);
      return answer(query) as T;
    },
    liveSparql(query: string) {
      const watched = { query, last: JSON.stringify(answer(query)), listeners: new Set<(s: never) => void>() };
      live.add(watched);
      return {
        first: Promise.resolve(),
        subscribe(listener: (s: never) => void) {
          watched.listeners.add(listener);
          return () => watched.listeners.delete(listener);
        },
        onStatus: () => () => {},
        dispose: () => void live.delete(watched),
      };
    },
    async getExpression(): Promise<null> {
      return null;
    },
  };

  return {
    perspective: perspective as typeof perspective & PerspectiveProxy,
    queries,
    link,
    type,
    create,
    remove,
    destroy,
    publish,
    predicateOf,
    watching: () => live.size,
  };
}
