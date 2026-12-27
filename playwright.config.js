import { defineConfig, devices } from "@playwright/test";
import vite from "./vite.config.js";

const port = 4173;
const url = `http://localhost:${port}${vite.base}`;

export default defineConfig({
  testDir: "e2e",
  use: {
    baseURL: url,
    // 別に用意した Chromium を使うときだけ指定する
    launchOptions: { executablePath: process.env.CHROMIUM_PATH },
  },
  webServer: { command: `vite preview --port ${port} --strictPort`, url },
  projects: [
    { name: "phone", use: { ...devices["Pixel 7"], viewport: { width: 360, height: 640 } } },
    { name: "desktop", use: { ...devices["Desktop Chrome"] } },
  ],
});
