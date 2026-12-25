import { defineConfig } from "vite";
import path from "path";

export default defineConfig({
  resolve: {
    alias: {
      // See scripts/webExecutorPlugin.js.
      "@coasys/ad4m-executor/browser": path.resolve(__dirname, "../web-executor/js/browser.ts"),
    },
  },
  optimizeDeps: {
    exclude: ["electron"],
  },
});
