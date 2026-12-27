// Run by scripts/build-we.sh after it installs WE: points every `@coasys/*` dependency of every
// WE package at this checkout's package, as a pnpm `link:` override would.
//
// A pnpm override cannot do it from outside: WE pins these packages in its own `pnpm.overrides`,
// and pnpm reads that manifest again from disk and applies it over anything a config file or flag
// sets. So the lockfile install stands and the dependency's symlink is repointed afterwards.
//
//   node scripts/link-we.cjs <we>           link, then check
//   node scripts/link-we.cjs <we> --check   check only: a later pnpm command may have reinstalled
const { execFileSync } = require('node:child_process')
const fs = require('node:fs')
const path = require('node:path')

// One entry per ad4m package WE depends on. A WE package that names another one fails the build,
// which would otherwise ship an app built from npm. WE's own `@coasys/*` packages (a `workspace:`
// dependency) are not ad4m's and stay as they are.
const LINKS = {
  '@coasys/ad4m': 'core',
  '@coasys/connect': 'connect-lib',
  '@coasys/identity-wasm': 'identity-wasm',
}

const FIELDS = ['dependencies', 'devDependencies', 'optionalDependencies']

/** Every `@coasys/*` dependency of the WE install at `we`: where it sits and where it belongs. */
function dependencies(we, root) {
  const manifests = execFileSync('git', ['-C', we, 'ls-files', '--', 'package.json', '*/package.json'], {
    encoding: 'utf8',
  })
    .split('\n')
    .filter(Boolean)
  const found = manifests.flatMap((manifest) => {
    const pkg = JSON.parse(fs.readFileSync(path.join(we, manifest), 'utf8'))
    const names = FIELDS.flatMap((field) =>
      Object.entries(pkg[field] ?? {})
        .filter(([, spec]) => !String(spec).startsWith('workspace:'))
        .map(([name]) => name),
    )
    return names
      .filter((name) => name.startsWith('@coasys/'))
      .map((name) => {
        if (!LINKS[name]) throw new Error(`${manifest}: ${name} has no in-tree package in scripts/link-we.cjs`)
        const installed = path.join(we, path.dirname(manifest), 'node_modules', name)
        return { manifest, name, installed, source: path.join(root, LINKS[name]) }
      })
  })
  if (!found.length) throw new Error(`no package in ${we} depends on an @coasys package`)
  return found
}

function link(we, root = path.resolve(__dirname, '..')) {
  for (const { manifest, name, installed, source } of dependencies(we, root)) {
    // lstat: only a symlink pnpm made is replaced, never a folder of files.
    if (!fs.lstatSync(installed, { throwIfNoEntry: false })?.isSymbolicLink()) {
      throw new Error(`${manifest}: ${name} is not installed at ${installed}`)
    }
    fs.unlinkSync(installed)
    fs.symlinkSync(source, installed, 'dir')
  }
}

function check(we, root = path.resolve(__dirname, '..')) {
  for (const { manifest, name, installed, source } of dependencies(we, root)) {
    const real = fs.existsSync(installed) ? fs.realpathSync(installed) : 'nothing'
    if (real !== fs.realpathSync(source)) {
      throw new Error(`${manifest}: ${name} resolves to ${real}, not ${source}`)
    }
  }
}

module.exports = { link, check, LINKS }

if (require.main === module) {
  const we = path.resolve(process.argv[2])
  try {
    if (process.argv[3] !== '--check') link(we)
    check(we)
  } catch (error) {
    console.error(`link-we: ${error.message}`)
    process.exit(1)
  }
}
