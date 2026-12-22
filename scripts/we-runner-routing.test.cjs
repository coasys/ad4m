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
for (const job of ['executor-linux', 'electron-linux', 'android']) {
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

const selector = (text, job) => {
  const expression = text.match(new RegExp(`\\n  ${job}:[\\s\\S]*?\\n    runs-on: \\$\\{\\{ (.*?) \\}\\}`))?.[1]
  assert.ok(expression, `${job}: runner selector must exist`)
  return new Function('inputs', 'vars', 'github', 'fromJSON', `return (${expression})`)
}

const webSource = fs.readFileSync(path.join(__dirname, '../.github/workflows/web.yml'), 'utf8')

test('web: build-apps.yml calls web.yml in a job named web, with the channel and publish', () => {
  const job = source.match(/\n  web:\n([\s\S]*?)(?:\n  \S|$)/)?.[1]
  assert.ok(job, 'build-apps.yml needs a job named web')
  assert.match(job, /uses: \.\/\.github\/workflows\/web\.yml/)
  assert.match(job, /secrets: inherit/)
  assert.doesNotMatch(job, /steps:/)
  const channel = job.match(/channel: \$\{\{ (.*?) \}\}/)?.[1]
  const deploy = job.match(/deploy: \$\{\{ (.*?) \}\}/)?.[1]
  assert.ok(channel && deploy, 'the call passes channel and deploy')
  const run = (inputs) => ({
    channel: new Function('inputs', `return (${channel})`)(inputs),
    deploy: new Function('inputs', `return (${deploy})`)(inputs),
  })
  assert.deepEqual(run({ publish: false }), { channel: 'development', deploy: false })
  assert.deepEqual(run({ publish: false, channel: 'staging' }), { channel: 'development', deploy: false })
  assert.deepEqual(run({ publish: true, channel: 'staging' }), { channel: 'staging', deploy: true })
  assert.deepEqual(run({ publish: true, channel: 'production' }), { channel: 'production', deploy: true })
  assert.deepEqual(run({ publish: true }), { channel: 'staging', deploy: true })
})

test('web.yml: a push to dev deploys the development universe; a release call is not cancelled by it', () => {
  assert.match(webSource, /\n  push:\n    branches: \[dev\]\n/)
  assert.doesNotMatch(webSource.match(/\n  push:[\s\S]*?\n(?=\S|  workflow_call)/)?.[0] ?? '', /paths/)
  // In a called workflow `github.event_name` is the caller's, so a release (a push to staging)
  // looks like a push. Only a direct run has no `inputs.channel`.
  const group = webSource.match(/group: \$\{\{ (.*?) \}\}/)?.[1]
  const cancel = webSource.match(/cancel-in-progress: \$\{\{ (.*?) \}\}/)?.[1]
  assert.ok(group && cancel, 'concurrency needs an expression for group and cancel-in-progress')
  const conc = (inputs, run_id) =>
    [group, cancel].map((e) => new Function('inputs', 'github', 'format', `return (${e})`)(inputs, { run_id }, (f, ...a) => f.replace(/\{(\d)\}/g, (_, i) => a[i])))
  assert.equal(conc({ channel: '' }, 1)[0], conc({ channel: '' }, 2)[0])
  assert.equal(conc({ channel: '' }, 1)[1], true)
  for (const channel of ['staging', 'production', 'development']) {
    assert.notEqual(conc({ channel }, 1)[0], conc({ channel }, 2)[0])
    assert.notEqual(conc({ channel }, 1)[0], conc({ channel: '' }, 1)[0])
    assert.equal(conc({ channel }, 1)[1], false)
  }
  const channel = webSource.match(/\n      CHANNEL: \$\{\{ (.*?) \}\}/)?.[1]
  const deploy = webSource.match(/\n      DEPLOY: \$\{\{ (.*?) \}\}/)?.[1]
  assert.ok(channel && deploy, 'web.yml derives channel and deploy')
  const derive = (inputs) => [channel, deploy].map((e) => new Function('inputs', `return (${e})`)(inputs))
  assert.deepEqual(derive({ channel: '', deploy: false }), ['development', true])
  assert.deepEqual(derive({ channel: 'staging', deploy: true }), ['staging', true])
  assert.deepEqual(derive({ channel: 'development', deploy: false }), ['development', false])
})

test('web.yml: only an unpublished call may use Marvin', () => {
  const select = selector(webSource, 'web')
  const github = { event: { pull_request: null }, repository: 'coasys/ad4m' }
  const run = (inputs) => select(inputs, { USE_SELF_HOSTED: 'true' }, github, JSON.parse)
  assert.deepEqual(run({ channel: 'development', deploy: false }), labels)
  assert.equal(run({ channel: 'development', deploy: true }), 'ubuntu-latest')
  assert.equal(run({ channel: 'staging', deploy: true }), 'ubuntu-latest')
  assert.equal(run({ channel: '', deploy: false }), 'ubuntu-latest')
  assert.equal(select({ channel: 'development', deploy: false }, {}, github, JSON.parse), 'ubuntu-latest')
  const fork = { event: { pull_request: { head: { repo: { full_name: 'someone/ad4m' } } } }, repository: 'coasys/ad4m' }
  assert.equal(select({ channel: 'development', deploy: false }, { USE_SELF_HOSTED: 'true' }, fork, JSON.parse), 'ubuntu-latest')
})

test('web.yml: each channel requires and deploys to its own Netlify site, with --prod', () => {
  const required = webSource.match(/- name: Require the Netlify secrets[\s\S]*?names: NETLIFY_AUTH_TOKEN \$\{\{ (.*?) \}\}/)?.[1]
  const deploy = webSource.match(/- name: Deploy to Netlify[\s\S]*?NETLIFY_SITE_ID: \$\{\{ (.*?) \}\}[\s\S]*?netlify-cli@[\d.]+ deploy ([^\n]*)/)
  assert.ok(required, 'the require step must name the site secret by channel')
  assert.ok(deploy, 'the deploy step must pick the site id by channel')
  // The steps read the derived channel from the job env, so the test feeds it the same way.
  const env = (value) => ({ CHANNEL: value })
  const requiredName = new Function('env', `return (${required})`)
  const siteId = new Function('env', 'secrets', `return (${deploy[1]})`)
  const secrets = { NETLIFY_SITE_ID: 'production-site', NETLIFY_STAGING_SITE_ID: 'staging-site', NETLIFY_DEV_SITE_ID: 'dev-site' }
  // The require step demands the channel's own secret, so an empty id fails there
  // instead of falling through to another site in the deploy step's `&& ||`.
  assert.equal(requiredName(env('production')), 'NETLIFY_SITE_ID')
  assert.equal(requiredName(env('staging')), 'NETLIFY_STAGING_SITE_ID')
  assert.equal(requiredName(env('development')), 'NETLIFY_DEV_SITE_ID')
  assert.equal(siteId(env('production'), secrets), 'production-site')
  assert.equal(siteId(env('staging'), secrets), 'staging-site')
  assert.equal(siteId(env('development'), secrets), 'dev-site')
  assert.match(deploy[2], /(?:^|\s)--prod(?:\s|$)/)
  assert.doesNotMatch(deploy[2], /--alias/)
  assert.match(webSource, /production \| staging \| development\) ;;/)
})

// A release uses the larger runner named by RELEASE_RUNNER_LINUX / RELEASE_RUNNER_MACOS when the
// variable is set; an unset or empty variable, and every build that is not a release, keep theirs.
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
