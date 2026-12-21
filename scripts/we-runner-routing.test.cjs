const fs = require('node:fs')
const path = require('node:path')
const assert = require('node:assert/strict')
const { test } = require('node:test')

// actionlint validates the Actions syntax/contexts. This table checks the same boolean
// selector's truth table, including null PR context on pushes and missing head metadata.
const source = fs.readFileSync(path.join(__dirname, '../.github/workflows/build-apps.yml'), 'utf8')
const labels = ['self-hosted', 'linux', 'x64', 'marvin-gh']
const events = {
  sameRepo: { pull_request: { head: { repo: { full_name: 'coasys/ad4m' } } } },
  fork: { pull_request: { head: { repo: { full_name: 'someone/ad4m' } } } },
  missingHeadRepo: { pull_request: { head: { repo: {} } } },
  push: { pull_request: null },
  dispatch: {},
}
for (const job of ['executor-linux', 'electron-linux', 'android', 'web']) {
  test(`${job}: release/fork/opt-out stay hosted; only opted-in trusted work uses Marvin`, () => {
    const pattern = new RegExp(`\\n  ${job}:[\\s\\S]*?\\n    runs-on: \\$\\{\\{ (.*?) \\}\\}`)
    const expression = source.match(pattern)?.[1]
    assert.ok(expression, 'runner selector must exist')
    // These expressions deliberately use only boolean logic/equality and fromJSON;
    // the test does not attempt to implement the entire Actions expression language.
    const select = new Function('inputs', 'vars', 'github', 'fromJSON', `return (${expression})`)
    for (const [name, event] of Object.entries(events)) {
      for (const publish of [false, true]) {
        for (const enabled of [undefined, 'false', 'true']) {
          const actual = select({ publish }, { USE_SELF_HOSTED: enabled }, { event, repository: 'coasys/ad4m' }, JSON.parse)
          const trusted = ['sameRepo', 'push', 'dispatch'].includes(name)
          const expected = !publish && enabled === 'true' && trusted ? labels : 'ubuntu-latest'
          assert.deepEqual(actual, expected, `${name}, publish=${publish}, USE_SELF_HOSTED=${enabled}`)
        }
      }
    }
  })
}

// A release uses the larger runner named by RELEASE_RUNNER_LINUX / RELEASE_RUNNER_MACOS when the
// variable is set; an unset or empty variable, and every build that is not a release, keep theirs.
const selector = (text, job) => {
  const expression = text.match(new RegExp(`\\n  ${job}:[\\s\\S]*?\\n    runs-on: \\$\\{\\{ (.*?) \\}\\}`))?.[1]
  assert.ok(expression, `${job}: runner selector must exist`)
  return new Function('inputs', 'vars', 'github', 'fromJSON', `return (${expression})`)
}

test('executor-linux: only a release takes RELEASE_RUNNER_LINUX', () => {
  const select = selector(source, 'executor-linux')
  const github = { event: { pull_request: null }, repository: 'coasys/ad4m' }
  const run = (publish, vars) => select({ publish }, vars, github, JSON.parse)
  assert.equal(run(true, { RELEASE_RUNNER_LINUX: 'linux-8-core' }), 'linux-8-core')
  assert.equal(run(true, { RELEASE_RUNNER_LINUX: 'linux-8-core', USE_SELF_HOSTED: 'true' }), 'linux-8-core')
  assert.equal(run(true, {}), 'ubuntu-latest')
  assert.equal(run(true, { RELEASE_RUNNER_LINUX: '' }), 'ubuntu-latest')
  assert.equal(run(false, { RELEASE_RUNNER_LINUX: 'linux-8-core' }), 'ubuntu-latest')
  assert.deepEqual(run(false, { RELEASE_RUNNER_LINUX: 'linux-8-core', USE_SELF_HOSTED: 'true' }), labels)
})

test('executor-macos: only a release takes RELEASE_RUNNER_MACOS', () => {
  const select = selector(source, 'executor-macos')
  const run = (publish, vars) => select({ publish }, vars, {}, JSON.parse)
  assert.equal(run(true, { RELEASE_RUNNER_MACOS: 'macos-15-xlarge' }), 'macos-15-xlarge')
  assert.equal(run(true, {}), 'macos-15')
  assert.equal(run(true, { RELEASE_RUNNER_MACOS: '' }), 'macos-15')
  assert.equal(run(false, { RELEASE_RUNNER_MACOS: 'macos-15-xlarge' }), 'macos-15')
})

test('seed executor: the release branches take RELEASE_RUNNER_LINUX, dev never', () => {
  const seed = fs.readFileSync(path.join(__dirname, '../.github/workflows/bootstrap-publish.yml'), 'utf8')
  const select = selector(seed, 'executor')
  const run = (ref_name, vars) => select({}, vars, { ref_name }, JSON.parse)
  const vars = { RELEASE_RUNNER_LINUX: 'linux-8-core' }
  assert.equal(run('staging', vars), 'linux-8-core')
  assert.equal(run('main', vars), 'linux-8-core')
  assert.equal(run('dev', vars), 'ubuntu-latest')
  assert.equal(run('staging', {}), 'ubuntu-latest')
})
