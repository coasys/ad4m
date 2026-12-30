const fs = require('node:fs')
const path = require('node:path')
const os = require('node:os')
const { spawnSync } = require('node:child_process')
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
for (const job of ['electron-linux']) {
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

test('executor-linux runs in a container, so it never goes to the self-hosted runner, which has no Docker', () => {
  const job = source.match(/\n  executor-linux:\n([\s\S]*?)\n    steps:/)?.[1]
  assert.match(job, /\n    container:\n/)
  const select = selector(source, 'executor-linux')
  for (const event of Object.values(events)) {
    const run = (publish, vars) => select({ publish }, vars, { event, repository: 'coasys/ad4m' }, JSON.parse)
    assert.equal(run(false, { USE_SELF_HOSTED: 'true', RELEASE_RUNNER_LINUX: 'large' }), 'ubuntu-latest')
    assert.equal(run(true, { USE_SELF_HOSTED: 'true' }), 'ubuntu-latest')
    assert.equal(run(true, { USE_SELF_HOSTED: 'true', RELEASE_RUNNER_LINUX: 'large' }), 'large')
  }
})

const webSource = fs.readFileSync(path.join(__dirname, '../.github/workflows/web.yml'), 'utf8')
const jobOf = (name) => {
  const body = webSource.match(new RegExp(`\\n  ${name}:\\n([\\s\\S]*?)(?=\\n  [a-z][a-z-]*:\\s*\\n|$)`))?.[1]
  assert.ok(body, `web.yml needs a job named ${name}`)
  return body
}
const buildJob = jobOf('build')
const deployJob = jobOf('deploy')
const stepOf = (job, name) => {
  const step = job.match(new RegExp(`- name: ${name}\\n([\\s\\S]*?)(?=\\n      - |$)`))?.[1]
  assert.ok(step, `missing step ${name}`)
  return step
}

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

test('web.yml: a push to dev deploys the development universe; no run cancels another', () => {
  assert.match(webSource, /\n  push:\n    branches: \[dev\]\n/)
  assert.doesNotMatch(webSource.match(/\n  push:[\s\S]*?\n(?=\S|  workflow_call)/)?.[0] ?? '', /paths/)
  // No concurrency group: in a shared group a re-run of an older dev push could cancel or replace
  // the run of the newest commit. Each run goes on its own; the dev-head check in `deploy` keeps
  // every run but the newest commit's from deploying.
  assert.doesNotMatch(webSource, /\nconcurrency:|\n    concurrency:/)
  // In a called workflow `github.event_name` is the caller's, so a release (a push to staging)
  // looks like a push. Only a direct run has no `inputs.channel`.
  const channel = webSource.match(/\n  CHANNEL: \$\{\{ (.*?) \}\}/)?.[1]
  const deploy = webSource.match(/\n  DEPLOY: \$\{\{ (.*?) \}\}/)?.[1]
  assert.ok(channel && deploy, 'web.yml derives channel and deploy in the workflow env')
  const derive = (inputs) => [channel, deploy].map((e) => new Function('inputs', `return (${e})`)(inputs))
  assert.deepEqual(derive({ channel: '', deploy: false }), ['development', true])
  assert.deepEqual(derive({ channel: 'staging', deploy: true }), ['staging', true])
  assert.deepEqual(derive({ channel: 'development', deploy: false }), ['development', false])
  // No job has a concurrency group of its own either.
  assert.doesNotMatch(buildJob, /concurrency:/)
  assert.doesNotMatch(deployJob, /concurrency:/)
})

test('web.yml: only an unpublished call may use Marvin', () => {
  const select = selector(webSource, 'build')
  const github = { event: { pull_request: null }, repository: 'coasys/ad4m' }
  const run = (inputs) => select(inputs, { USE_SELF_HOSTED: 'true' }, github, JSON.parse)
  assert.deepEqual(run({ channel: 'development', deploy: false }), labels)
  assert.equal(run({ channel: 'development', deploy: true }), 'ubuntu-latest')
  assert.equal(run({ channel: 'staging', deploy: true }), 'ubuntu-latest')
  assert.equal(run({ channel: '', deploy: false }), 'ubuntu-latest')
  assert.equal(select({ channel: 'development', deploy: false }, {}, github, JSON.parse), 'ubuntu-latest')
  const pr = (repo) => ({ event: { pull_request: { head: { repo } } }, repository: 'coasys/ad4m' })
  const unpublished = (gh) => select({ channel: 'development', deploy: false }, { USE_SELF_HOSTED: 'true' }, gh, JSON.parse)
  assert.deepEqual(unpublished(pr({ full_name: 'coasys/ad4m' })), labels)
  assert.equal(unpublished(pr({ full_name: 'someone/ad4m' })), 'ubuntu-latest')
  assert.equal(unpublished(pr({})), 'ubuntu-latest')
})

test('web.yml: the build job holds no secret; the deploy job runs no repository code', () => {
  assert.doesNotMatch(buildJob, /secrets\./)
  assert.doesNotMatch(buildJob, /NETLIFY/)
  assert.match(buildJob, /actions\/upload-artifact@v4/)
  assert.match(buildJob, /path: target\/browser\/web/)
  assert.match(buildJob, /retention-days: 1/)
  assert.match(buildJob, /if-no-files-found: error/)
  // "Re-run all jobs" uploads the same name again in the same run.
  assert.match(buildJob, /overwrite: true/)
  assert.match(buildJob, /git clean -ffdx/)
  assert.match(deployJob, /needs: build/)
  assert.match(deployJob, /\n    runs-on: ubuntu-latest\n/)
  assert.match(deployJob, /\n    if: inputs\.channel == '' \|\| inputs\.deploy\n/)
  assert.match(deployJob, /permissions:\n      contents: read/)
  assert.match(deployJob, /actions\/download-artifact@v4/)
  assert.doesNotMatch(deployJob, /actions\/checkout/)
  assert.doesNotMatch(deployJob, /uses: \.\//)
  assert.doesNotMatch(deployJob, /run: scripts\//)
  assert.doesNotMatch(deployJob, /pnpm/)
  // The artifact the deploy downloads is the one the build uploaded.
  const up = buildJob.match(/upload-artifact@v4[\s\S]*?name: (\S+)/)?.[1]
  const down = deployJob.match(/download-artifact@v4[\s\S]*?name: (\S+)/)?.[1]
  assert.ok(up && up === down, `artifact names differ: ${up} / ${down}`)
})

test('web.yml: a dev run deploys only while its commit is the head of dev; a release always deploys', () => {
  const step = stepOf(deployJob, 'Check that dev has not moved on')
  assert.match(step, /\n        if: inputs\.channel == ''\n/)
  assert.match(step, /GH_TOKEN: \$\{\{ github\.token \}\}/)
  assert.match(step, /SHA: \$\{\{ github\.sha \}\}/)
  assert.match(step, /branches\/dev/)
  assert.match(stepOf(deployJob, 'Deploy to Netlify'), /if: steps\.head\.outputs\.stale != 'true'/)
  assert.match(step, /id: head/)
  // Run the script with a gh that reports a chosen head.
  const script = step.match(/run: \|\n([\s\S]*)$/)[1].replace(/^ {10}/gm, '')
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'gh-'))
  fs.writeFileSync(path.join(dir, 'gh'), '#!/bin/sh\necho "$FAKE_HEAD"\n', { mode: 0o755 })
  const run = (head) => {
    const out = path.join(dir, 'out')
    fs.writeFileSync(out, '')
    const r = spawnSync('bash', ['-e', '-c', script], {
      env: { PATH: `${dir}:${process.env.PATH}`, FAKE_HEAD: head, SHA: 'aaa', REPO: 'coasys/ad4m', GH_TOKEN: 't', GITHUB_OUTPUT: out },
      encoding: 'utf8',
    })
    assert.equal(r.status, 0, r.stderr)
    return { stdout: r.stdout, output: fs.readFileSync(out, 'utf8') }
  }
  const same = run('aaa')
  assert.doesNotMatch(same.output, /stale=true/)
  const moved = run('bbb')
  assert.match(moved.output, /stale=true/)
  assert.match(moved.stdout, /::notice::/)
})

test('web.yml: each channel requires and deploys to its own Netlify site, with --prod', () => {
  const requireStep = stepOf(deployJob, 'Require the Netlify secrets')
  const required = requireStep.match(/NAMES: NETLIFY_AUTH_TOKEN \$\{\{ (.*?) \}\}/)?.[1]
  const deploy = stepOf(deployJob, 'Deploy to Netlify').match(/NETLIFY_SITE_ID: \$\{\{ (.*?) \}\}[\s\S]*?netlify-cli@[\d.]+ deploy ([^\n]*)/)
  assert.ok(required, 'the require step must name the site secret by channel')
  assert.ok(deploy, 'the deploy step must pick the site id by channel')
  for (const name of ['NETLIFY_AUTH_TOKEN', 'NETLIFY_SITE_ID', 'NETLIFY_STAGING_SITE_ID', 'NETLIFY_DEV_SITE_ID']) {
    assert.match(requireStep, new RegExp(`${name}: \\$\\{\\{ secrets\\.${name} \\}\\}`))
  }
  assert.match(requireStep, /::error::/)
  // The steps read the derived channel from the workflow env, so the test feeds it the same way.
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
  // The require step fails, naming the secret, when it is empty.
  const script = requireStep.match(/run: \|\n([\s\S]*)$/)[1].replace(/^ {10}/gm, '')
  const check = (vars) => spawnSync('bash', ['-e', '-c', script], { env: { PATH: process.env.PATH, ...vars }, encoding: 'utf8' })
  const ok = check({ NAMES: 'NETLIFY_AUTH_TOKEN NETLIFY_DEV_SITE_ID', NETLIFY_AUTH_TOKEN: 't', NETLIFY_DEV_SITE_ID: 's' })
  assert.equal(ok.status, 0)
  const bad = check({ NAMES: 'NETLIFY_AUTH_TOKEN NETLIFY_DEV_SITE_ID', NETLIFY_AUTH_TOKEN: 't', NETLIFY_DEV_SITE_ID: '' })
  assert.notEqual(bad.status, 0)
  assert.match(bad.stdout, /::error::.*NETLIFY_DEV_SITE_ID/)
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
  assert.equal(run(false, { RELEASE_RUNNER_LINUX: 'linux-8-core', USE_SELF_HOSTED: 'true' }), 'ubuntu-latest')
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
