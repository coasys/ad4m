/**
 * SHACL-AF Node Expressions for property transforms.
 *
 * A `NodeExpression` is a JSON-serializable tree that describes how to transform
 * a resolved property value. Unlike JS lambdas, these are portable and inspectable.
 * The SDK reads (`evaluateNodeExpression`) and the executor's model query evaluate
 * them with the same rules.
 *
 * Each expression is a tagged union that evaluates to a `Value` (JSON-compatible).
 */

/**
 * Union type representing all supported transform expressions.
 * Each variant maps to a SHACL-AF §6 expression construct.
 */
export type NodeExpression =
  | { type: 'focus' }
  | { type: 'literal'; value: string | number | boolean }
  | { type: 'path'; predicate: string }
  | { type: 'exists'; expr: NodeExpression }
  | { type: 'if'; cond: NodeExpression; then: NodeExpression; else?: NodeExpression }
  | { type: 'concat'; args: NodeExpression[] }
  | { type: 'coalesce'; args: NodeExpression[] }
  | { type: 'function'; iri: string; args: NodeExpression[] };

/** Null, false and an empty string, list or object are not true. A number is true here. */
function isTruthy(value: unknown): boolean {
  if (value === null || value === undefined || value === false || value === '') return false;
  if (Array.isArray(value)) return value.length > 0;
  return typeof value !== 'object' || Object.keys(value).length > 0;
}

/** A file data object as a data URI. Another value stays as it is. */
function decodeFile(value: unknown): unknown {
  const file = value as { data_base64?: unknown; file_type?: unknown } | null;
  if (!file || typeof file !== 'object' || typeof file.data_base64 !== 'string') return value;
  return `data:${typeof file.file_type === 'string' ? file.file_type : 'image/png'};base64,${file.data_base64}`;
}

/** The key that a path predicate names: its last part after `#`, `/` or `://`. */
function localName(predicate: string): string {
  for (const mark of ['#', '/']) {
    const at = predicate.lastIndexOf(mark);
    if (at >= 0) return predicate.slice(at + 1);
  }
  return predicate;
}

/**
 * The value that `expr` gives for `focus`, the resolved value of a property. A path reads a key of
 * `focus`. A value that does not exist is null. An unknown function gives `focus`.
 */
export function evaluateNodeExpression(expr: NodeExpression, focus: unknown): unknown {
  const of = (inner: NodeExpression) => evaluateNodeExpression(inner, focus);
  switch (expr.type) {
    case 'focus':
      return focus;
    case 'literal':
      return expr.value;
    case 'path': {
      const key = localName(expr.predicate);
      const object = focus as Record<string, unknown> | null;
      const holds = object && typeof object === 'object' && !Array.isArray(object);
      return holds && Object.prototype.hasOwnProperty.call(object, key) ? object[key] : null;
    }
    case 'exists': {
      const found = of(expr.expr);
      // Zero is not there. In the condition of an `if`, zero is true.
      return found !== 0 && isTruthy(found);
    }
    case 'if':
      if (isTruthy(of(expr.cond))) return of(expr.then);
      return expr.else ? of(expr.else) : null;
    case 'concat':
      return expr.args
        .map(of)
        .filter((part) => part !== null && part !== undefined)
        .map((part) => (typeof part === 'object' ? JSON.stringify(part) : String(part)))
        .join('');
    case 'coalesce':
      return expr.args.map(of).find((part) => part !== null && part !== undefined) ?? null;
    case 'function':
      if (expr.iri !== 'ad4m://fn/defaultFileDecode') return focus;
      return decodeFile(expr.args.length ? of(expr.args[0]) : focus);
  }
}

/**
 * Type guard to check if a value is a valid NodeExpression.
 */
export function isNodeExpression(v: unknown): v is NodeExpression {
  if (typeof v !== 'object' || v === null) return false;
  const obj = v as any;
  const type = obj.type;

  switch (type) {
    case 'focus':
      return typeof obj.type === 'string';
    case 'literal':
      return typeof obj.value === 'string' || typeof obj.value === 'number' || typeof obj.value === 'boolean';
    case 'path':
      return typeof obj.predicate === 'string';
    case 'exists':
      return isNodeExpression(obj.expr);
    case 'if':
      return isNodeExpression(obj.cond) && isNodeExpression(obj.then) &&
             (obj.else === undefined || isNodeExpression(obj.else));
    case 'concat':
      return Array.isArray(obj.args) && obj.args.every(isNodeExpression);
    case 'coalesce':
      return Array.isArray(obj.args) && obj.args.every(isNodeExpression);
    case 'function':
      return typeof obj.iri === 'string' && Array.isArray(obj.args) && obj.args.every(isNodeExpression);
    default:
      return false;
  }
}
