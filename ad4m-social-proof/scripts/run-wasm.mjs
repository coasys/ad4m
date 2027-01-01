// Runs the benchmark suite of ad4m-social-proof in Node. Usage:
//   node run-wasm.mjs <glue-dir> [nVrcs] [iters] [k ...]
// <glue-dir> is the output of `wasm-bindgen --target nodejs`. Prints one JSON row per line.
import { createRequire } from 'node:module';
import { resolve } from 'node:path';

const [dir, n = '1000', iters = '3', ...ks] = process.argv.slice(2);
const require = createRequire(import.meta.url);
const glue = require(resolve(dir, 'ad4m_social_proof.js'));
const kList = new Uint32Array((ks.length ? ks : ['3', '10', '30']).map(Number));
console.log(glue.runSuiteJson(Number(n), Number(iters), kList));
