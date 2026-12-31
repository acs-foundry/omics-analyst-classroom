import { expect, request, test } from "@playwright/test";
import { spawn, type ChildProcess } from "node:child_process";
import { randomBytes } from "node:crypto";
import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";

const PORT = 8801;
const BASE_URL = `http://127.0.0.1:${PORT}`;
const REPO = resolve(import.meta.dirname, "..", "..");

let proc: ChildProcess | null = null;
let dataRoot = "";
const token = randomBytes(24).toString("hex");

test.beforeAll(async () => {
  dataRoot = mkdtempSync(join(tmpdir(), "oa-e2e-classroom-"));
  const env: NodeJS.ProcessEnv = {
    ...process.env,
    OA_PROFILE: "classroom",
    OA_WEB_DIST: join(REPO, "web", "dist"),
    OA_SESSION_TOKEN: token,
    OA_TEST_MODE: "1",
  };
  delete env.CRAFT_DATA_DIR;
  proc = spawn(
    join(REPO, ".venv", "bin", "python"),
    ["-m", "oa", "serve", "--raiz", dataRoot, "--puerto", String(PORT), "--workers", "1"],
    { env, stdio: "pipe" },
  );
  const deadline = Date.now() + 90_000;
  while (Date.now() < deadline) {
    try {
      const r = await fetch(`${BASE_URL}/api/health`);
      if (r.ok) return;
    } catch {
      /* aún arrancando */
    }
    await new Promise((res) => setTimeout(res, 250));
  }
  throw new Error("oa serve con OA_PROFILE=classroom no arrancó a tiempo.");
});

test.afterAll(() => {
  proc?.kill("SIGTERM");
  if (dataRoot) rmSync(dataRoot, { recursive: true, force: true });
});

test("C3: si /api/profile falla no se muestra la suite completa y Reintentar carga Classroom", async ({ browser }) => {
  const ctx = await browser.newContext({ viewport: { width: 1400, height: 1000 } });
  const page = await ctx.newPage();
  await page.goto(`${BASE_URL}/?token=${token}`);
  await page.route("**/api/profile", (route) => route.abort());
  await page.reload();

  await expect(page.getByTestId("profile-retry")).toBeVisible();
  for (const excluded of [
    "suite-tab-hub",
    "suite-tab-oa",
    "suite-tab-la",
    "suite-tab-ma",
    "header-kb-sql",
    "home-kb-sql",
    "open-suite-guide",
    "root-picker",
  ]) {
    await expect(page.getByTestId(excluded)).toHaveCount(0);
  }
  await page.unroute("**/api/profile");
  await page.getByTestId("profile-retry").click();
  await expect(page).toHaveTitle("Omics Atelier Classroom");
  await expect(page.getByText("Omics Atelier Classroom").first()).toBeVisible();
  await expect(page.getByTestId("suite-tab-hub")).toHaveCount(0);
  await ctx.close();
});

test("perfil classroom: flujo completo y sin suites ni paneles excluidos", async ({ browser }) => {
  const ctx = await browser.newContext({ viewport: { width: 1400, height: 1000 } });
  const page = await ctx.newPage();
  const r = await page.goto(`${BASE_URL}/?token=${token}`);
  expect(r?.ok()).toBeTruthy();

  await expect(page).toHaveTitle("Omics Atelier Classroom");
  await expect(page.getByText("Omics Atelier Classroom").first()).toBeVisible();
  for (const excluded of [
    "suite-tab-hub",
    "suite-tab-oa",
    "suite-tab-la",
    "suite-tab-ma",
    "header-kb-sql",
    "home-kb-sql",
    "open-suite-guide",
    "root-picker",
  ]) {
    await expect(page.getByTestId(excluded)).toHaveCount(0);
  }
  await expect(page.getByText("Transcriptomics (counts)")).toHaveCount(0);
  await expect(page.getByText("Microbiome Analysis")).toHaveCount(0);
  await expect(page.getByText("Multi-Omics Integration (DIABLO / MOFA2)")).toHaveCount(0);
  await expect(page.getByText("Statistical Analysis [metadata table]")).toHaveCount(0);
  await expect(page.getByText("CraftBio KB SQL & Literature")).toHaveCount(0);

  await page.getByTestId("module-Statistical Analysis [one factor]").click();
  await expect(page.getByText("No subas datos personales ni de pacientes")).toBeVisible();
  await page.getByTestId("project-name").fill("clase1");
  await page.getByTestId("create-project").click();

  await expect(page.getByTestId("fmt-pd")).toHaveCount(0);
  await expect(page.getByTestId("fmt-counts")).toHaveCount(0);
  await page.getByTestId("upload-tab-demo").click();
  await expect(page.getByTestId("demo-rnaseq_counts")).toHaveCount(0);
  await expect(page.getByTestId("demo-microbiome")).toHaveCount(0);
  await expect(page.getByTestId("demo-multiomics_2block")).toHaveCount(0);
  await page.getByTestId("demo-metabolomics_qc").click();

  await expect(page.getByTestId("proceed")).toBeVisible();
  await page.getByTestId("proceed").click();

  for (const excludedNav of [
    "nav-kbsql",
    "nav-ebamsam",
    "nav-splsda",
    "nav-som",
    "nav-svm",
    "nav-elasticnet",
    "nav-metaboanalystr",
    "timer",
  ]) {
    await expect(page.getByTestId(excludedNav)).toHaveCount(0);
  }

  await page.getByTestId("normalize").click();
  await expect(page.getByTestId("norm-ok")).toBeVisible();

  await page.getByTestId("nav-volcano").click();
  await page.getByTestId("submit").click();
  await expect(page.getByTestId("n-significant")).toBeVisible();

  await page.getByTestId("nav-enrichment").click();
  await expect(page.getByTestId("enr-gsea")).toHaveCount(0);
  await expect(page.getByTestId("enr-gsva")).toHaveCount(0);
  await expect(page.getByTestId("open-pathcraft")).toHaveCount(0);

  await page.getByTestId("nav-pca").click();
  await page.getByTestId("submit-chemo").click();
  await expect(page.getByTestId("chemo-plot")).toBeVisible();

  await page.getByTestId("nav-plsda").click();
  const perm = page.getByTestId("c-permutations");
  await expect(perm).toHaveValue("200");
  await expect(perm).toHaveAttribute("max", "200");

  await page.getByTestId("nav-download").click();
  await expect(page.getByTestId("dl-zip")).toBeVisible();
  await expect(page.getByTestId("dl-html")).toHaveCount(0);
  await expect(page.getByTestId("dl-docx")).toHaveCount(0);
  await expect(page.getByTestId("dl-vectorcraft")).toHaveCount(0);
  await expect(page.getByTestId("open-pathcraft")).toHaveCount(0);

  const zipHref = await page.getByTestId("dl-zip").getAttribute("href");
  expect(zipHref).toBeTruthy();
  const apiCtx = await request.newContext({ baseURL: BASE_URL, storageState: await ctx.storageState() });
  const zipRes = await apiCtx.get(zipHref!);
  expect(zipRes.status()).toBe(200);
  expect((await zipRes.body()).length).toBeGreaterThan(500);

  // Biomarker Analysis: solo Classical ROC y Multivariate Explorer (sin Tester ni Machine learning)
  await page.getByText("Omics Atelier Classroom").first().click();
  await page.getByTestId("module-Biomarker Analysis").click();
  await page.getByRole("button", { name: "clase1", exact: true }).click();
  await expect(page.getByTestId("nav-classicalroc")).toBeVisible();
  await expect(page.getByTestId("nav-multiroc")).toBeVisible();
  await expect(page.getByTestId("nav-tester")).toHaveCount(0);
  await expect(page.getByText("Machine learning")).toHaveCount(0);

  await apiCtx.dispose();
  await ctx.close();
});
