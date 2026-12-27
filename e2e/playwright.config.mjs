import { defineConfig, devices } from '@playwright/test';

const port = 8090; // not 8080, which `make serve` and run.sh use
const url = `http://127.0.0.1:${port}`;

export default defineConfig({
  testDir: 'tests',
  globalSetup: './local-only.mjs',
  timeout: 45_000,
  expect: { timeout: 10_000 },
  workers: 3,
  forbidOnly: !!process.env.CI,
  retries: process.env.CI ? 1 : 0,
  reporter: process.env.CI ? [['github'], ['html', { open: 'never' }]] : 'list',
  use: {
    ...devices['Desktop Chrome'],
    baseURL: url,
    actionTimeout: 10_000,
    trace: 'retain-on-failure',
  },
  webServer: {
    command: 'node serve.mjs',
    env: { PORT: String(port) },
    url,
    reuseExistingServer: false,
  },
});
