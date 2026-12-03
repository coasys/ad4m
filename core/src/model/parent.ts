/**
 * The parent of an instance: the predicate and the relation that a `parent` scope names. A read uses
 * it to walk to the instances, and a write uses it to link a new instance under its parent.
 */
import { getRelationsMetadata } from './decorators';
import type { Scope, TraverseScope } from './types';
import { isContainedScope, isContainmentTraversal, isTraverseScope } from './types';

/**
 * Narrow a scope to the one-parent forms, for the paths that write a link.
 *
 * A traversal describes a read outward from several anchors. Creating a record
 * "under" one would have to pick which, and nothing in the scope says -- so this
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

/**
 * The predicate of a `parent` scope.
 *
 * - Raw form (`{ id, predicate }`): the predicate itself.
 * - Model form (`{ model, id, field? }`): the predicate of the relation of `model` that
 *   {@link resolveParentRelation} names.
 */
export function resolveParentPredicate(parent: Scope, childCtor: Function): string {
  if ('predicate' in parent && parent.predicate) return parent.predicate;

  // Containment has one predicate for each containment edge: there is no single one to give.
  if (isContainedScope(parent) || isContainmentTraversal(parent)) {
    throw new Error('parent(): a containment scope { id } names no single predicate');
  }

  const model = parent as { model: any; field?: string };
  return getRelationsMetadata(model.model)[resolveParentRelation(model, childCtor)].predicate;
}

/**
 * The name of the relation of a model-form parent (`{ model, id, field? }`)
 * that holds `childCtor`: `field` when given, else the one relation whose
 * `target()` is `childCtor`.
 */
export function resolveParentRelation(parent: { model: any; field?: string }, childCtor: Function): string {
  const { model } = parent;
  const relMeta = getRelationsMetadata(model);

  if (parent.field) {
    if (!relMeta[parent.field]) {
      throw new Error(`parent(): field "${parent.field}" is not a registered relation on ${model.name}`);
    }
    return parent.field;
  }

  for (const [name, entry] of Object.entries(relMeta)) {
    if (entry.target && entry.target() === childCtor) {
      return name;
    }
  }
  throw new Error(
    `parent(): could not resolve predicate -- no relation on ${model.name} targets ${(childCtor as any).name || 'the queried class'}`,
  );
}
