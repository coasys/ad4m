// Builds the package into `pkg/`: `ad4m-browser-custody` for wasm32 in release, wasm-bindgen for
// the `web` target (`browser_custody.js`, its types and `browser_custody_bg.wasm`), and the
// hand-written glue from `js/` beside them. From anywhere: `node ad4m-browser-custody/scripts/build.mjs`
// (or `pnpm run build` in the package).
//
// The wasm-bindgen CLI must be the version `Cargo.lock` pins for the `wasm-bindgen` crate (the
// two refuse each other otherwise): `cargo install wasm-bindgen-cli --version <that version> --locked`.
// It is looked up at `$WASM_BINDGEN_BIN` or on `PATH`. `wasm-opt -Oz` runs over the module when it is
// on the `PATH` (`WASM_OPT=0` skips it). Uses `CARGO_TARGET_DIR` when it is set.
import { execFileSync } from 'node:child_process';
import { copyFileSync, mkdirSync, readFileSync, readdirSync, renameSync, rmSync, statSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { gzipSync } from 'node:zlib';
import { fileURLToPath } from 'node:url';

const pkgRoot = join(dirname(fileURLToPath(import.meta.url)), '..');
const root = join(pkgRoot, '..');
const run = (cmd, args, opts = {}) => execFileSync(cmd, args, { stdio: 'inherit', cwd: root, ...opts });
const output = (cmd, args) => execFileSync(cmd, args, { cwd: root, encoding: 'utf8' });

const locked = /name = "wasm-bindgen"\nversion = "([^"]+)"/.exec(readFileSync(join(root, 'Cargo.lock'), 'utf8'))?.[1];
const cli = process.env.WASM_BINDGEN_BIN || 'wasm-bindgen';
let have;
try {
  have = /wasm-bindgen (\S+)/.exec(output(cli, ['--version']))?.[1];
} catch {
  // reported below
}
if (!locked || have !== locked) {
  console.error(
    `wasm-bindgen CLI ${have ?? 'not found'}, but Cargo.lock pins ${locked}. ` +
      `Install it: cargo install wasm-bindgen-cli --version ${locked} --locked (or set WASM_BINDGEN_BIN).`,
  );
  process.exit(1);
}

const target = 'wasm32-unknown-unknown';
run('cargo', ['build', '-p', 'ad4m-browser-custody', '--release', '--target', target, '--locked']);
const targetDir = JSON.parse(output('cargo', ['metadata', '--format-version', '1', '--no-deps'])).target_directory;

const out = join(pkgRoot, 'pkg');
rmSync(out, { recursive: true, force: true });
mkdirSync(out, { recursive: true });
run(cli, [
  join(targetDir, target, 'release', 'ad4m_browser_custody.wasm'),
  '--target', 'web',
  '--typescript',
  '--out-dir', out,
  '--out-name', 'browser_custody',
]);

const wasm = join(out, 'browser_custody_bg.wasm');
const size = (what) => {
  const bytes = readFileSync(wasm);
  console.log(`browser-custody (${what}): raw ${bytes.length} bytes, gzip ${gzipSync(bytes, { level: 9 }).length} bytes`);
};
size('wasm-bindgen');
if (process.env.WASM_OPT !== '0') {
  try {
    run('wasm-opt', [
      '-Oz', '--enable-bulk-memory', '--enable-nontrapping-float-to-int', '--enable-sign-ext',
      '--enable-mutable-globals', '--enable-reference-types', '--enable-multivalue',
      wasm, '-o', `${wasm}.opt`,
    ]);
    renameSync(`${wasm}.opt`, wasm);
    size('wasm-opt -Oz');
  } catch (error) {
    if (error.code !== 'ENOENT') throw error;
  }
}

for (const file of readdirSync(join(pkgRoot, 'js'))) {
  if (statSync(join(pkgRoot, 'js', file)).isFile()) copyFileSync(join(pkgRoot, 'js', file), join(out, file));
}
console.log(`browser-custody package: ${out}`);
