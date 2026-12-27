// node --test scripts/we-version-code.test.cjs
const test = require('node:test')
const assert = require('node:assert')
const { versionCode } = require('./we-version-code.cjs')

test('a later release has a higher code', () => {
  const releases = ['0.13.0', '0.13.1-staging.2', '0.13.1-staging.27', '0.13.1', '0.13.2-staging.1', '0.14.0', '1.0.0']
  const codes = releases.map(versionCode)
  assert.deepStrictEqual(codes, [...codes].sort((a, b) => a - b))
  assert.strictEqual(new Set(codes).size, codes.length)
  assert.strictEqual(versionCode('0.13.1-staging.27'), 13010027)
  assert.strictEqual(versionCode('0.13.1'), 13019999)
})

test("the code stays under Android's limit", () => {
  assert.ok(versionCode('20.99.99') <= 2100000000)
})

test('a version with no code is refused', () => {
  for (const version of ['', '1.0', '0.13.1-staging', '0.13.1-staging.9999', '0.13.1-alpha.3', '0.100.0', '21.0.0']) {
    assert.throws(() => versionCode(version), /no version code/, version)
  }
})
