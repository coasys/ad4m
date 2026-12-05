import { defineConfig } from 'vitest/config';
import path from 'path';

export default defineConfig({
  resolve: {
    alias: {
      // See scripts/webExecutorPlugin.js.
      '@coasys/ad4m-executor/browser': path.resolve(__dirname, '../web-executor/js/browser.ts'),
    },
  },
  test: {
    environment: 'happy-dom',
    include: ['src/**/*.test.ts'],
  },
});
