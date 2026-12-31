import { defineConfig } from "@playwright/test";
import { execFileSync } from "node:child_process";
import { randomBytes } from "node:crypto";
import { existsSync, mkdtempSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";

// La web se prueba contra `oa serve` real (motor R incluido) con una carpeta de proyectos temporal.
const root = mkdtempSync(join(tmpdir(), "oa-e2e-"));
const repo = resolve(import.meta.dirname, "..");
// La config se evalúa también en cada worker: el token y el estado se fijan una sola vez (en el proceso principal).
process.env.OA_E2E_TOKEN ??= randomBytes(24).toString("hex");
const e2eToken = process.env.OA_E2E_TOKEN;
process.env.OA_E2E_STATE ??= join(mkdtempSync(join(tmpdir(), "oa-e2e-state-")), "state.json");
const statePath = process.env.OA_E2E_STATE;
// KB de PathCraft mínima y sintética para el enriquecimiento (la real no está en el CI)
const kb = mkdtempSync(join(tmpdir(), "oa-e2e-kb-"));
execFileSync("python3", [`${repo}/tests/fixtures/make_test_kb.py`, kb]);
// En local se usa un navegador Chromium ya instalado (Brave por defecto; PW_CHROMIUM para otro). En el CI, el
// Chromium que descarga Playwright.
const localChromium = process.env.CI ? undefined : (process.env.PW_CHROMIUM ?? (existsSync("/usr/bin/brave") ? "/usr/bin/brave" : undefined));

export default defineConfig({
  testDir: "e2e",
  globalSetup: "./e2e/global-setup.ts",
  timeout: 240_000,
  workers: 1,
  expect: { timeout: 120_000 },
  use: {
    baseURL: "http://127.0.0.1:8799",
    storageState: statePath,
    viewport: { width: 1400, height: 1000 },
    launchOptions: localChromium ? { executablePath: localChromium } : {},
  },
  webServer: {
    command: `${repo}/.venv/bin/python -m oa serve --raiz ${root} --puerto 8799 --workers 1`,
    url: "http://127.0.0.1:8799/api/health",
    timeout: 120_000,
    reuseExistingServer: false,
    env: { OA_WEB_DIST: `${repo}/web/dist`, CRAFT_DATA_DIR: kb, OA_SESSION_TOKEN: e2eToken, OA_TEST_MODE: "1" },
  },
});
