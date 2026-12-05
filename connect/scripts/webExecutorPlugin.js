// Resolves `@coasys/ad4m-executor/browser` (the web executor's page side, the future npm package's
// `browser` entry) to its source in this repo: web-executor/js/browser.ts. Connect imports it
// dynamically, only when the user picks "Run ADAM in this browser".
//
// `executorDefines` bakes the ad4m commit the built dist was made of into browserExecutor.ts
// (`AD4M_EXECUTOR_SNAPSHOT`), so the built connect resolves the `@coasys/ad4m-executor` snapshot
// of the same commit. The snapshot publish sets the env; a release or dev build leaves it empty
// and connect reads the npm tarball of its version.
const path = require("path");

const BROWSER_ENTRY = path.resolve(__dirname, "../../web-executor/js/browser.ts");

module.exports = {
  BROWSER_ENTRY,
  webExecutorPlugin: () => ({
    name: "ad4m-executor-browser",
    setup(build) {
      build.onResolve({ filter: /^@coasys\/ad4m-executor\/browser$/ }, () => ({ path: BROWSER_ENTRY }));
    },
  }),
  executorDefines: () => ({
    AD4M_EXECUTOR_SNAPSHOT: JSON.stringify(process.env.AD4M_EXECUTOR_SNAPSHOT ?? ""),
  }),
};
