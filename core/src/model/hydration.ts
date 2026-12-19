/**
 * hydration.ts — Instance hydration helpers extracted from Ad4mModel.
 *
 * After the Rust model_query pipeline migration, most hydration logic moved
 * to Rust. This file retains:
 *   - normalizeValue(), snapshotOf() — snapshot dirty-tracking
 */

// ──────────────────────────────────────────────────────────
//  Pure helpers
// ──────────────────────────────────────────────────────────

/**
 * Normalize a value for snapshot storage.
 * Arrays of model instances are reduced to their `.id` strings so that
 * dirty-tracking compares stable identifiers instead of object references.
 */
export function normalizeValue(value: any): any {
  if (Array.isArray(value)) {
    return value.map((v: any) =>
      v && typeof v === 'object' && typeof v.id === 'string' ? v.id : copyJson(v),
    );
  }
  return copyJson(value);
}

/**
 * A JSON object value is copied, so a snapshot keeps what the field held when it
 * was taken even if the caller changes that object afterwards (the write queued
 * in a transaction is a copy too). Any other value is returned as it is.
 */
function copyJson(value: any): any {
  return isPlainObject(value) ? JSON.parse(JSON.stringify(value)) : value;
}

function isPlainObject(value: any): boolean {
  return value !== null && typeof value === 'object' && Object.getPrototypeOf(value) === Object.prototype;
}

/** Whether two normalized values are the same: JSON objects by content, anything else by `===`. */
export function sameValue(a: any, b: any): boolean {
  if (isPlainObject(a) && isPlainObject(b)) return JSON.stringify(a) === JSON.stringify(b);
  return a === b;
}

/** A property that is not also a relation (`@HasOne` registers both).
 *  Own keys only: `in` is true for inherited names such as `toString`. */
export function isPropertyOnly(
  metadata: { properties: Record<string, unknown>; relations: Record<string, unknown> },
  field: string,
): boolean {
  return Object.prototype.hasOwnProperty.call(metadata.properties, field)
    && !Object.prototype.hasOwnProperty.call(metadata.relations, field);
}

/**
 * Snapshot form of a field's value. An array held by a property (not a
 * relation) is one JSON value, e.g. an array of objects from
 * `fromJSONSchema`. It is compared whole, as its JSON text: reducing its
 * elements to `.id` would hide an edit that keeps the ids, sorting would hide
 * a reorder, and `save()` would then skip the field. A cycle makes
 * `JSON.stringify` throw, and that error reaches the caller, as it does when
 * the write path stores the array through `Literal.from`. Catching it and
 * keeping only the element ids would let an edit to another field compare
 * equal. The text is wrapped in `{ jsonArray }` so it never equals a scalar
 * string with the same contents (`["x"]` vs `'["x"]'`). A plain object is
 * wrapped in `{ jsonObject }` so an ordinary value cannot equal that array
 * tag (`["x"]` vs `{ jsonArray: '["x"]' }`). `sameValue` compares either
 * wrapper by content.
 */
export function snapshotOf(value: any, propertyOnly: boolean): any {
  if (propertyOnly && Array.isArray(value)) {
    return { jsonArray: JSON.stringify(value) };
  }
  if (propertyOnly && isPlainObject(value)) {
    return { jsonObject: JSON.stringify(value) };
  }
  return normalizeValue(Array.isArray(value) ? [...value] : value);
}
