import { request } from "@playwright/test";

// Entra como lo hace el lanzador: /?token=... -> 303 -> cookie de sesión HttpOnly. El resto del e2e usa esa cookie.
export default async function globalSetup(): Promise<void> {
  const token = process.env.OA_E2E_TOKEN!;
  const ctx = await request.newContext({ baseURL: "http://127.0.0.1:8799" });
  const r = await ctx.get(`/?token=${token}`, { maxRedirects: 0 });
  if (r.status() !== 303) throw new Error(`/?token= debía responder 303, respondió ${r.status()}`);
  if (!(r.headers()["set-cookie"] ?? "").includes("oa_session=")) throw new Error("falta la cookie de sesión");
  await ctx.storageState({ path: process.env.OA_E2E_STATE! });
  await ctx.dispose();
}
