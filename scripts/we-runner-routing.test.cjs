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

test('web: a release deploys --prod to the Netlify site of its own channel', () => {
  const required = source.match(/- name: Require the Netlify secrets[\s\S]*?names: NETLIFY_AUTH_TOKEN \$\{\{ (.*?) \}\}/)?.[1]
  const deploy = source.match(/- name: Deploy to Netlify[\s\S]*?NETLIFY_SITE_ID: \$\{\{ (.*?) \}\}[\s\S]*?netlify-cli@[\d.]+ deploy ([^\n]*)/)
  assert.ok(required, 'the require step must name the site secret by channel')
  assert.ok(deploy, 'the deploy step must pick the site id by channel')
  const requiredName = new Function('inputs', `return (${required})`)
  const siteId = new Function('inputs', 'secrets', `return (${deploy[1]})`)
  const secrets = { NETLIFY_SITE_ID: 'production-site', NETLIFY_STAGING_SITE_ID: 'staging-site' }
  // The require step demands the channel's own secret, so an empty production id fails there
  // instead of falling through to the staging site in the deploy step's `&& ||`.
  assert.equal(requiredName({ channel: 'production' }), 'NETLIFY_SITE_ID')
  assert.equal(requiredName({ channel: 'staging' }), 'NETLIFY_STAGING_SITE_ID')
  assert.equal(siteId({ channel: 'production' }, secrets), 'production-site')
  assert.equal(siteId({ channel: 'staging' }, secrets), 'staging-site')
  assert.match(deploy[2], /(?:^|\s)--prod(?:\s|$)/)
  assert.doesNotMatch(deploy[2], /--alias/)
})
