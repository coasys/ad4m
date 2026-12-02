/**
 * Reads of a model class as plain SPARQL.
 *
 * `findBySparql` builds the queries from the decorators of the class and sends them with
 * `perspective.querySparql`. The dataset of the executor applies the rules (which links are
 * admitted, which value of a property is current, which records are members of a class), so the
 * queries hold no guard patterns. A page takes two queries: one SELECT for the ids, in order,
 * and one SELECT for the links and current values of those ids.
 *
 * It reads a part of what `Ad4mModel.findAll` reads, and it refuses the rest with an error:
 * see {@link SparqlRead}.
 */

import type { CallOptions } from "../apiClient";
import { Literal } from "../Literal";
import type { PerspectiveProxy } from "../perspectives/PerspectiveProxy";
import type { Ad4mModel } from "./Ad4mModel";
import { getPropertiesMetadata, getRelationsMetadata } from "./decorators";
import type { PropertyMetadataEntry, RelationMetadataEntry } from "./decorators";
import { resolveParentPredicate } from "./query-common";
import { isTraverseScope } from "./types";
import type { IncludeMap, Query } from "./types";

/**
 * The part of a {@link Query} the mapper reads.
 *
 * - `parent`: one parent, `{ id, predicate }` or `{ model, id, field? }`.
 * - `where`: `id` or a property, equal to one value or to one of a list. It matches the current
 *   value.
 * - `order`: one key, `createdAt` or a property. Without it, `createdAt` ascending.
 * - `include`: relations with a target class, `true` or `{ include }`.
 * - `linkStatus`: `"shared"`, or none for all admitted links.
 */
export type SparqlRead = Pick<Query, "parent" | "where" | "order" | "limit" | "offset" | "include" | "linkStatus">;

const SUPPORTED_KEYS = ["parent", "where", "order", "limit", "offset", "include", "linkStatus"];

const REIFIES = "<http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies>";
const TIMESTAMP = "<ad4m://ontology/timestamp>";
const AUTHOR = "<ad4m://ontology/author>";
const XSD = "http://www.w3.org/2001/XMLSchema#";
const RDF_JSON = "http://www.w3.org/1999/02/22-rdf-syntax-ns#JSON";

type ModelClass = typeof Ad4mModel & (new (...args: any[]) => Ad4mModel);

interface Term {
  value: string;
  /** Set for a literal: its datatype IRI. */
  datatype?: string;
}

/** The fields of a class, by the way a read gets their values. */
interface Fields {
  /** Single-valued properties and to-one relations: the current-value graph holds them. */
  current: { name: string; predicate: string }[];
  /** Values read from the links themselves: flags and to-many relations. */
  linked: { name: string; predicate: string; many: boolean; datatype?: string }[];
  /** Relations held by the other end. */
  reverse: { name: string; predicate: string; many: boolean }[];
  /** Typed relations: a target counts only when it is a member of the target class. */
  targets: { name: string; predicate: string; targetClass: string; many: boolean }[];
  /** Every predicate of a link the record holds itself. */
  predicates: string[];
  /**
   * The predicates whose links give `createdAt`, `updatedAt` and `author`: those of the
   * record's own data, not those of typed relations.
   */
  timed: string[];
}

function isIri(value: string): boolean {
  return /^[a-zA-Z][a-zA-Z0-9+.-]*:[^<>"{}|^`\\\x00-\x20]*$/.test(value);
}

function iri(value: string): string {
  if (!isIri(value)) {
    throw new Error(`sparql-mapper: "${value}" is not an IRI`);
  }
  return `<${value}>`;
}

/** The class is in the type index when a flag or a required property marks its instances. */
function isIndexed(cls: Function): boolean {
  return Object.values(getPropertiesMetadata(cls)).some((p) => p.flag || p.required);
}

function refuse(cls: Function, name: string, what: string): never {
  throw new Error(`sparql-mapper: ${cls.name}.${name} has ${what}; read this class with findAll`);
}

function fieldsOf(cls: Function): Fields {
  const fields: Fields = { current: [], linked: [], reverse: [], targets: [], predicates: [], timed: [] };
  const relations: [string, RelationMetadataEntry][] = Object.entries(getRelationsMetadata(cls));
  // A to-one relation has a property entry too. The relation entry says what it is.
  const properties: [string, PropertyMetadataEntry][] = Object.entries(getPropertiesMetadata(cls)).filter(
    ([name]) => !relations.some(([relation]) => relation === name),
  );
  const many = new Set(relations.filter(([, r]) => r.kind === "hasMany").map(([, r]) => r.predicate));
  const own = new Set<string>();
  const timed = new Set<string>();

  for (const [name, p] of properties) {
    if (p.getter) refuse(cls, name, "a getter");
    if (p.resolveLanguage) refuse(cls, name, "a resolve language");
    if (p.transform) refuse(cls, name, "a transform");
    if (p.collection) refuse(cls, name, "a collection property");
    if (!p.through) refuse(cls, name, "no predicate");
    own.add(p.through);
    timed.add(p.through);
    if (p.flag) fields.linked.push({ name, predicate: p.through, many: false });
    else if (many.has(p.through)) refuse(cls, name, "a predicate that a to-many relation also uses");
    else fields.current.push({ name, predicate: p.through });
  }

  for (const [name, r] of relations) {
    if (r.getter) refuse(cls, name, "a getter");
    if (r.where) refuse(cls, name, "a relation filter");
    if (r.ordering) refuse(cls, name, "an ordering");
    const reverse = r.kind === "belongsToOne" || r.kind === "belongsToMany";
    if (reverse) {
      fields.reverse.push({ name, predicate: r.predicate, many: r.kind === "belongsToMany" });
    } else {
      own.add(r.predicate);
      if (r.kind === "hasMany") {
        fields.linked.push({ name, predicate: r.predicate, many: true, datatype: r.datatype });
      } else {
        fields.current.push({ name, predicate: r.predicate });
      }
    }
    if (reverse) continue;
    const target = r.filter === false ? undefined : (r.target?.() as Function | undefined);
    if (target && isIndexed(target)) {
      const targetClass = (target as any).queriedAs();
      fields.targets.push({ name, predicate: r.predicate, targetClass, many: r.kind === "hasMany" });
    } else {
      timed.add(r.predicate);
    }
  }
  fields.predicates = [...own];
  fields.timed = [...timed];
  return fields;
}

const NUMERIC = ["integer", "decimal", "double", "float", "long", "int"].map((t) => XSD + t);

/** The value of a term, as the executor's hydration gives it. */
function valueOf(term: Term): unknown {
  if (term.datatype === undefined) return term.value;
  if (term.datatype === `${XSD}boolean`) return term.value === "true";
  if (NUMERIC.includes(term.datatype)) return Number(term.value);
  if (term.datatype === RDF_JSON) {
    const json = JSON.parse(term.value);
    // A signed expression reads as its data.
    return json && json.data !== undefined && json.author !== undefined && json.proof !== undefined
      ? json.data
      : json;
  }
  return term.value;
}

/** A member of a relation: decoded when the relation has a datatype, else in link-target form. */
function memberOf(term: Term, datatype: string | undefined): unknown {
  if (term.datatype === undefined) return term.value;
  return datatype ? valueOf(term) : Literal.from(valueOf(term)).toUrl();
}

function equalsFilter(variable: string, expected: unknown): string {
  const values = Array.isArray(expected) ? expected : [expected];
  if (values.length === 0) return "FILTER(false)";
  const tests = values.map((v) => {
    if (typeof v === "string") return `STR(${variable}) = ${JSON.stringify(v)}`;
    if (typeof v === "boolean" || (typeof v === "number" && Number.isFinite(v))) return `${variable} = ${v}`;
    throw new Error("sparql-mapper: `where` takes a value or a list of values");
  });
  return `FILTER(${tests.join(" || ")})`;
}

/**
 * The link that gives a record its `createdAt` order, as `model_query` selects it: the flag
 * link, else the links of a required property.
 */
function orderPattern(cls: Function): string {
  const properties = Object.values(getPropertiesMetadata(cls));
  // A flag value in `literal:` form is stored as a literal, so it cannot be written as an IRI.
  const flag = properties.find((p) => p.flag && p.initial && isIri(p.initial) && !p.initial.startsWith("literal:"));
  const marker = flag ?? properties.find((p) => p.required)!;
  const object = flag ? iri(flag.initial!) : "?marked";
  const triple = `?source ${iri(marker.through!)} ${object}`;
  return `${triple} . ?r ${REIFIES} <<( ${triple} )>> ; ${TIMESTAMP} ?at .`;
}

/** The graphs a read uses, and the way it writes a link pattern. */
function datasetOf(perspective: PerspectiveProxy, read: SparqlRead) {
  const shared = read.linkStatus === "shared";
  if (read.linkStatus && !shared) {
    throw new Error(`sparql-mapper: linkStatus "${read.linkStatus}" is not supported`);
  }
  // On a perspective with more than one owner, the dataset of a client has no derived graph
  // that holds `Local` evidence.
  if (!shared && (perspective.owners?.length ?? 0) > 1) {
    throw new Error('sparql-mapper: a perspective with more than one owner needs linkStatus "shared"');
  }
  return {
    types: shared ? "<ad4m://derived/shared>" : "<ad4m://derived/all>",
    current: shared ? "<ad4m://derived/current-shared>" : "<ad4m://derived/current>",
    links: (patterns: string) => (shared ? `GRAPH <ad4m://graph/shared> { ${patterns} }` : patterns),
  };
}

/** The included relations of a read, with the nested include of each. Refuses the other forms. */
function includesOf(cls: Function, include: IncludeMap | undefined) {
  return Object.entries(include ?? {})
    .filter(([, sub]) => sub)
    .map(([name, sub]) => {
      const relation = getRelationsMetadata(cls)[name];
      if (!relation?.target || relation.polymorphic) {
        throw new Error(`sparql-mapper: include "${name}" needs a relation with one target class`);
      }
      if (typeof sub === "object" && Object.keys(sub as object).some((k) => k !== "include")) {
        throw new Error(`sparql-mapper: include "${name}" takes only a nested \`include\``);
      }
      const nested = typeof sub === "object" ? (sub as { include?: IncludeMap }).include : undefined;
      return { name, target: relation.target() as unknown as ModelClass, nested };
    });
}

/** The ids query of a read: members of the class, filtered, in order, paged. */
export function idsQuery(cls: ModelClass, perspective: PerspectiveProxy, read: SparqlRead): string {
  const unknown = Object.keys(read).filter((k) => !SUPPORTED_KEYS.includes(k));
  if (unknown.length > 0) {
    throw new Error(`sparql-mapper: unsupported query keys: ${unknown.join(", ")}`);
  }
  // The records of an abstract class use the predicates of their own classes.
  if ((cls as any).isAbstract) {
    throw new Error(`sparql-mapper: ${cls.name} is an abstract class; read this class with findAll`);
  }
  if (!isIndexed(cls)) {
    throw new Error(`sparql-mapper: ${cls.name} has no flag and no required property`);
  }
  includesOf(cls, read.include);
  const graphs = datasetOf(perspective, read);
  const fields = fieldsOf(cls);
  const propertyPredicate = (name: string): string => {
    const found = fields.current.find((f) => f.name === name);
    if (!found) throw new Error(`sparql-mapper: ${cls.name}.${name} is not a single-valued property`);
    return iri(found.predicate);
  };

  const order = Object.entries(read.order ?? { createdAt: "ASC" });
  if (order.length !== 1) throw new Error("sparql-mapper: `order` takes one key");
  const [key, direction] = order[0];
  const dir = String(direction).toUpperCase() === "DESC" ? "DESC" : "ASC";

  // The order link goes first: the join planner of the store starts from it.
  const patterns = key === "createdAt" ? [graphs.links(orderPattern(cls))] : [];
  patterns.push(`GRAPH ${graphs.types} { ?source a ${iri((cls as any).queriedAs())} }`);
  if (read.parent) {
    if (isTraverseScope(read.parent) || !("predicate" in read.parent || "model" in read.parent)) {
      throw new Error("sparql-mapper: `parent` must name one id and one predicate");
    }
    const predicate = iri(resolveParentPredicate(read.parent, cls));
    patterns.push(graphs.links(`${iri(read.parent.id)} ${predicate} ?source .`));
  }
  Object.entries(read.where ?? {}).forEach(([name, expected], i) => {
    if (name === "id") {
      const ids = (Array.isArray(expected) ? expected : [expected]) as string[];
      patterns.push(`VALUES ?source { ${ids.map(iri).join(" ")} }`);
      return;
    }
    const variable = `?where${i}`;
    patterns.push(`GRAPH ${graphs.current} { ?source ${propertyPredicate(name)} ${variable} }`);
    patterns.push(equalsFilter(variable, expected));
  });

  let select = "?source (MIN(?at) AS ?created)";
  let orderBy = `${dir}(?created)`;
  if (key !== "createdAt") {
    const predicate = propertyPredicate(key);
    patterns.push(`OPTIONAL { GRAPH ${graphs.current} { ?source ${predicate} ?key } }`);
    select = "?source (SAMPLE(?key) AS ?sortKey)";
    orderBy = `ASC(IF(BOUND(?sortKey), 0, 1)) ${dir}(?sortKey)`;
  }
  const page =
    (read.offset ? ` OFFSET ${Math.trunc(read.offset)}` : "") +
    (read.limit !== undefined ? ` LIMIT ${Math.trunc(read.limit)}` : "");
  return `SELECT ${select} WHERE {\n  ${patterns.join("\n  ")}\n} GROUP BY ?source ORDER BY ${orderBy} ASC(?source)${page}`;
}

/**
 * The data query of a page: the links and the current values of `ids`. `?k` says what a row is:
 * a link of the record (`l`), a current value (`c`), a link that another record holds to it
 * (`h`), or a target that is a member of the class of a typed relation (`m`).
 */
export function dataQuery(cls: ModelClass, perspective: PerspectiveProxy, read: SparqlRead, ids: string[]): string {
  const graphs = datasetOf(perspective, read);
  const fields = fieldsOf(cls);
  const values = (variable: string, items: string[]) => `VALUES ${variable} { ${items.map(iri).join(" ")} }`;
  const branches = [
    `${values("?p", fields.predicates)} ` +
      graphs.links(`?source ?p ?v . ?r ${REIFIES} <<( ?source ?p ?v )>> ; ${TIMESTAMP} ?at ; ${AUTHOR} ?by .`) +
      ` BIND("l" AS ?k)`,
  ];
  if (fields.current.length > 0) {
    branches.push(
      `${values("?p", fields.current.map((f) => f.predicate))} GRAPH ${graphs.current} { ?source ?p ?v } BIND("c" AS ?k)`,
    );
  }
  if (fields.reverse.length > 0) {
    branches.push(
      `${values("?p", fields.reverse.map((f) => f.predicate))} ` +
        graphs.links(`?v ?p ?source . ?r ${REIFIES} <<( ?v ?p ?source )>> ; ${TIMESTAMP} ?at .`) +
        ` BIND("h" AS ?k)`,
    );
  }
  if (fields.targets.length > 0) {
    const pairs = fields.targets.map((t) => `(${iri(t.predicate)} ${iri(t.targetClass)})`).join(" ");
    branches.push(
      `VALUES (?p ?tc) { ${pairs} } ${graphs.links("?source ?p ?v .")} GRAPH ${graphs.types} { ?v a ?tc } BIND("m" AS ?k)`,
    );
  }
  // Each branch binds the ids itself, so the store reads only the links of the page.
  const page = values("?source", ids);
  return `SELECT ?source ?k ?p ?v (DATATYPE(?v) AS ?dt) ?at ?by ?tc WHERE {
  { ${branches.map((branch) => `${page} ${branch}`).join(" }\n  UNION { ")} }
}`;
}

/** A row of {@link dataQuery}: the lexical form of each bound variable. */
interface Row {
  source: string;
  k: "l" | "c" | "h" | "m";
  p: string;
  v: string;
  /** Set when `v` is a literal. */
  dt?: string;
  at?: string;
  by?: string;
  tc?: string;
}

interface Link {
  predicate: string;
  target: Term;
  at: string;
  by?: string;
}

/** Builds the instance objects of a page from the rows of {@link dataQuery}, in the order of `ids`. */
export function mapRows(cls: ModelClass, ids: string[], rows: Row[]): Record<string, any>[] {
  const fields = fieldsOf(cls);
  const current = new Map<string, Term>();
  const members = new Set<string>();
  const links = new Map<string, Link[]>();
  const held = new Map<string, Link[]>();
  for (const row of rows) {
    const term: Term = { value: row.v, datatype: row.dt };
    if (row.k === "m") {
      members.add(`${row.v} ${row.tc}`);
    } else if (row.k === "c") {
      current.set(`${row.source} ${row.p}`, term);
    } else {
      const into = row.k === "l" ? links : held;
      const list = into.get(row.source) ?? [];
      list.push({ predicate: row.p, target: term, at: row.at!, by: row.by });
      into.set(row.source, list);
    }
  }

  const byTime = (a: Link, b: Link) => a.at.localeCompare(b.at) || a.target.value.localeCompare(b.target.value);
  return ids.map((id) => {
    const own = (links.get(id) ?? []).sort(byTime);
    const reverse = (held.get(id) ?? []).sort(byTime);
    const instance: Record<string, any> = { id, baseExpression: id };
    const counts = (name: string, target: string) => {
      const typed = fields.targets.find((t) => t.name === name);
      return !typed || members.has(`${target} ${typed.targetClass}`);
    };
    // A typed to-one relation with no member as its target reads as `null`.
    for (const field of fields.targets) {
      if (!field.many) instance[field.name] = null;
    }
    for (const field of fields.current) {
      const term = current.get(`${id} ${field.predicate}`);
      if (term && counts(field.name, term.value)) instance[field.name] = valueOf(term);
    }
    for (const field of fields.linked) {
      const targets = own.filter((l) => l.predicate === field.predicate && counts(field.name, l.target.value));
      if (field.many) {
        instance[field.name] = [...new Set(targets.map((l) => memberOf(l.target, field.datatype)))];
      } else if (targets.length > 0) {
        instance[field.name] = valueOf(targets[targets.length - 1].target);
      }
    }
    for (const field of fields.reverse) {
      const holders = [...new Set(reverse.filter((l) => l.predicate === field.predicate).map((l) => l.target.value))];
      if (field.many) instance[field.name] = holders;
      else if (holders.length > 0) instance[field.name] = holders[holders.length - 1];
    }
    const timed = own.filter((l) => fields.timed.includes(l.predicate));
    if (timed.length > 0) {
      instance.createdAt = timed[0].at;
      instance.timestamp = timed[0].at;
      instance.author = timed[0].by;
      instance.updatedAt = timed[timed.length - 1].at;
    }
    return instance;
  });
}

async function readObjects(
  cls: ModelClass,
  perspective: PerspectiveProxy,
  read: SparqlRead,
  options?: CallOptions,
): Promise<Record<string, any>[]> {
  const rows = await perspective.querySparql<{ source: string }[]>(idsQuery(cls, perspective, read), options);
  const ids = rows.map((r) => r.source);
  if (ids.length === 0) return [];
  const data = await perspective.querySparql<Row[]>(dataQuery(cls, perspective, read, ids), options);
  const objects = mapRows(cls, ids, data);
  await includeRelations(cls, perspective, read, objects, options);
  return objects;
}

/** Replaces the ids of each included relation with the objects of the targets. */
async function includeRelations(
  cls: ModelClass,
  perspective: PerspectiveProxy,
  read: SparqlRead,
  objects: Record<string, any>[],
  options?: CallOptions,
): Promise<void> {
  for (const { name, target, nested } of includesOf(cls, read.include)) {
    const wanted = [...new Set(objects.flatMap((o) => o[name] ?? []))] as string[];
    if (wanted.length === 0) continue;
    const found = await readObjects(
      target,
      perspective,
      { where: { id: wanted }, linkStatus: read.linkStatus, include: nested },
      options,
    );
    const byId = new Map(found.map((o) => [o.id, o]));
    for (const object of objects) {
      const value = object[name];
      if (Array.isArray(value)) object[name] = value.map((id) => byId.get(id) ?? id);
      else if (value !== undefined) object[name] = byId.get(value) ?? value;
    }
  }
}

/**
 * Reads instances of `cls` with plain SPARQL. The instances are the same as those of
 * `cls.findAll`, so `save()` and `delete()` work on them.
 */
export async function findBySparql<T extends Ad4mModel>(
  cls: (new (...args: any[]) => T) & typeof Ad4mModel,
  perspective: PerspectiveProxy,
  read: SparqlRead = {},
  options?: CallOptions,
): Promise<T[]> {
  const instances = await readObjects(cls as unknown as ModelClass, perspective, read, options);
  return (cls as any).parseModelResult(perspective, { instances }, read.include);
}
