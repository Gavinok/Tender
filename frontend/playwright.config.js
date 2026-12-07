// The fit tests (test/fit), against the built frontend in dist/ with the API
// stood in. `make fit` builds dist/ first.
import { defineConfig } from "@playwright/test";

const PORT = 4173;
// CI keeps a browsable report too, for the artifact of a failed run
const CI = process.env["CI"] !== undefined;

export default defineConfig({
  testDir: "test/fit",
  // Traces and screenshots land in test-results/, which CI uploads on failure
  outputDir: "test-results",
  reporter: CI ? [["list"], ["html", { open: "never", outputFolder: "playwright-report" }]] : [["list"]],
  use: {
    baseURL: `http://localhost:${String(PORT)}`,
    permissions: [],
    // Kept only for a failed test, so a failure can be seen rather than guessed at
    trace: "retain-on-failure",
    screenshot: "only-on-failure",
  },
  webServer: { command: `node test/fit/server.js ${String(PORT)}`, port: PORT, reuseExistingServer: true },
});
