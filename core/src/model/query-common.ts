/**
 * Shared query helpers for the model query builder, and {@link toWireQuery}:
 * an SDK {@link Query} as the executor's `ModelQueryInput`.
 */

import type { IncludeProjection, Query, RelationSubQuery, Scope, TraverseScope } from "./types";
import { isContainedScope, isContainmentTraversal, isTraverseScope } from "./types";
import { getRelationsMetadata } from "./decorators";
import type { RelationMetadataEntry } from "./decorators";
import type { IncludeValue, ModelQueryInput, ProjectionInput } from "../generated/api";

/**
 * The IRI the executor names `cls` by (`queriedAs`: its target class), or
 * `undefined` for something that is not a declared model class.
 */
export function classKey(cls: unknown): string | undefined {
  try {
    const key = (cls as any)?.queriedAs?.();
    return typeof key === 'string' ? key : undefined;
  } catch {
    return undefined;
  }
}

/**
 * `query` over the class `ctor`, as the executor reads it. The executor takes
 * what a class declares from its shape, so this writes only what it cannot
 * know from there: the predicate of a model-form `parent`, `$` keys of an
 * `include` as `projections` (each tagged with its relation's target class),
 * `order` as a list, and the classes a polymorphic relation can build as its
 * `preferClasses`. Every other key travels as written, so the executor refuses
 * one it does not know. `includeAll` is expanded before this
 * (`Ad4mModel.withIncludeAll`). The caller's query is left as it was.
 */
export function toWireQuery(query: Query, ctor: Function): ModelQueryInput {
  const { parent, includeAll, preferClasses, ...rest } = query;
  const wire = wireSubQuery(rest, ctor);
  if (parent) wire.parent = wireParent(parent, ctor);
  return wire;
}

function wireSubQuery(query: RelationSubQuery, ctor: Function | undefined): ModelQueryInput {
  const { include, order, ...rest } = query;
  const wire = { ...rest } as ModelQueryInput;
  if (order) wire.order = Object.entries(order);
  // `null` reads both statuses, like unset.
  if (wire.linkStatus === null) delete wire.linkStatus;
  const relations = ctor ? getRelationsMetadata(ctor) : {};
  for (const [key, value] of Object.entries(include ?? {})) {
    if (key.startsWith('$')) {
      const projection = value as IncludeProjection;
      (wire.projections ??= {})[key] = wireProjection(projection, relations[projection.from]);
    } else {
      (wire.include ??= {})[key] = wireInclude(value as boolean | RelationSubQuery, relations[key], key);
    }
  }
  return wire;
}

function wireInclude(
  value: boolean | RelationSubQuery,
  meta: RelationMetadataEntry | undefined,
  relation: string,
): IncludeValue {
  if (value === false) return false;
  const sub: RelationSubQuery = value === true ? {} : { ...value };
  const polymorphic = sub.polymorphic ?? meta?.polymorphic ?? false;
  // The classes this call site can build are the classes it wants the targets
  // read as. Sent with the query, so the same query reads the same wherever it
  // runs. It ranks and does not narrow.
  if (meta?.polymorphic && polymorphic && sub.preferClasses === undefined) {
    const classes = (meta.instantiateAs?.() ?? [])
      .map(classKey)
      .filter((key): key is string => key !== undefined);
    if (classes.length) sub.preferClasses = classes;
  }
  // The members of a polymorphic relation are of several classes, so there is
  // none to read the nested keys against: the executor does it per member.
  const target = sub.include && !polymorphic ? targetOf(meta, relation) : undefined;
  const wire = wireSubQuery(sub, target);
  return value === true && Object.keys(wire).length === 0 ? true : wire;
}

function wireProjection(projection: IncludeProjection, meta: RelationMetadataEntry | undefined): ProjectionInput {
  const { order, ...rest } = projection;
  const wire = { ...rest } as ProjectionInput;
  if (order) wire.order = Object.entries(order);
  const target = wire.targetClassName ?? classKey(targetOf(meta, projection.from));
  if (target) wire.targetClassName = target;
  return wire;
}

/**
 * The class a relation targets. A thunk over a class that an import cycle has
 * not initialised yet throws `ReferenceError`; anything else is a broken
 * declaration, so it is said out loud.
 */
function targetOf(meta: RelationMetadataEntry | undefined, relation: string): Function | undefined {
  try {
    return meta?.target?.();
  } catch (e) {
    const say = e instanceof ReferenceError ? console.debug : console.warn;
    say(`model query: target class unavailable for '${relation}':`, e);
    return undefined;
  }
}

function wireParent(parent: Scope, childCtor: Function): ModelQueryInput['parent'] {
  // Containment: the executor resolves the predicates from the installed classes.
  if (isContainedScope(parent)) return parent;
  // `model` and `field` only name the predicate, and a class does not travel.
  const { model, field, ...scope } = parent as any;
  if (isTraverseScope(parent)) scope.ids = ([] as string[]).concat(parent.ids);
  if (!isContainmentTraversal(parent)) scope.predicate = resolveParentPredicate(parent, childCtor);
  return scope;
}

/**
 * The `totalCount` of a model query sent with `count: true`. The executor
 * answers such a query with a count, so an answer without one is an error,
 * not zero matches.
 */
export function requireTotalCount(answer: { totalCount?: number } | null | undefined): number {
  const totalCount = answer?.totalCount;
  if (typeof totalCount !== "number") {
    throw new Error("model query asked for a count (count: true) but the answer has no totalCount");
  }
  return totalCount;
}

/**
 * Resolves the predicate for a parent query.
 *
 * Uses TS discriminated union narrowing:
 * - Raw form (`{ id, predicate }`) → predicate used as-is
 * - Model form (`{ model, id, field? }`) → lookup from relation metadata
 *   - With `field`: direct key lookup
 *   - Without `field`: scan for a relation whose `target()` matches `childCtor`
 */
/**
 * Narrow a scope to the one-parent forms, for the paths that write a link.
 *
 * A traversal describes a read outward from several anchors. Creating a record
 * "under" one would have to pick which, and nothing in the scope says — so this
 * refuses rather than guessing at the first of the list. The executor's write
 * scopes refuse it for the same reason.
 */
export function requireSingleParent(parent: Scope): Exclude<Scope, TraverseScope> {
  if (isTraverseScope(parent)) {
    throw new Error(
      'parent(): a traverse scope describes a read and names no single parent to write under. ' +
        'Use { id, predicate } or { model, id } when creating a record under a parent.',
    );
  }
  return parent;
}

export function resolveParentPredicate(
  parent: Scope,
  childCtor: Function,
): string {
  // Raw form — explicit predicate
  if ('predicate' in parent) return parent.predicate;

  // Containment form — one predicate per containment edge, resolved by the
  // executor from the installed classes. There is no single one to return.
  if (isContainedScope(parent) || isContainmentTraversal(parent)) {
    throw new Error(
      'parent(): a containment scope { id } names no single predicate; the executor resolves ' +
        'it. Use the model query path (findAll / query / subscribe) to read it.',
    );
  }

  // Model form — resolve from relation metadata
  const name = resolveParentRelation(parent, childCtor);
  return getRelationsMetadata(parent.model)[name].predicate;
}

/**
 * The name of the relation of a model-form parent (`{ model, id, field? }`)
 * that holds `childCtor`: `field` when given, else the one relation whose
 * `target()` is `childCtor`.
 */
export function resolveParentRelation(
  parent: { model: any; field?: string },
  childCtor: Function,
): string {
  const { model } = parent;
  const relMeta = getRelationsMetadata(model);

  // Direct lookup by field name when provided
  if (parent.field) {
    if (!relMeta[parent.field]) {
      throw new Error(
        `parent(): field "${parent.field}" is not a registered relation on ${model.name}`,
      );
    }
    return parent.field;
  }

  // Fallback: scan for a relation whose target matches the child class
  for (const [name, entry] of Object.entries(relMeta)) {
    if (entry.target && entry.target() === childCtor) {
      return name;
    }
  }
  throw new Error(
    `parent(): could not resolve predicate — no relation on ${model.name} targets ${(childCtor as any).name || 'the queried class'}`,
  );
}
