import { readFileSync } from 'node:fs'
import { createHash } from 'node:crypto'
import { test } from 'node:test'
import assert from 'node:assert/strict'

// Independent JS reference for the restricted canonicalization v1 contract; Rust consumes the
// same committed vectors. This is not a general RFC 8785 implementation.
function canonical(value) {
  if (typeof value === 'number') throw new Error('numbers forbidden')
  if (Array.isArray(value)) return `[${value.map(canonical).join(',')}]`
  if (value !== null && typeof value === 'object') {
    return `{${Object.keys(value)
      .sort((a, b) => Buffer.compare(Buffer.from(a), Buffer.from(b)))
      .map(key => `${JSON.stringify(key)}:${canonical(value[key])}`).join(',')}}`
  }
  return JSON.stringify(value)
}

const vectors = JSON.parse(readFileSync(new URL('../seeds/test-vectors/canonical-v1.json', import.meta.url)))
for (const [i, vector] of vectors.entries()) {
  test(`canonical seed hash v1 vector ${i}`, () => {
    const text = canonical(JSON.parse(vector.input))
    assert.equal(text, vector.canonical)
    assert.equal(`sha256:${createHash('sha256').update(text).digest('hex')}`, vector.sha256)
  })
}
test('canonical seed hash rejects numeric values', () => {
  assert.throws(() => canonical({ n: 1 }), /numbers forbidden/)
})
