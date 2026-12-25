// The web executor's page side. Inside this repo the builds resolve it to
// ../web-executor/js/browser.ts (scripts/webExecutorPlugin.js, vitest.config.ts); it will be the
// `browser` entry of the npm package @coasys/ad4m-executor.
declare module '@coasys/ad4m-executor/browser' {
  import type { WebExecutorModule } from './browserExecutor';
  export const startTabExecutor: WebExecutorModule['startTabExecutor'];
}
