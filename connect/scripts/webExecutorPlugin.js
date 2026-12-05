// Resolves `@coasys/ad4m-executor/browser` (the web executor's page side, the future npm package's
// `browser` entry) to its source in this repo: web-executor/js/browser.ts. Connect imports it
// dynamically, only when the user picks "Run ADAM in this browser".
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
};
