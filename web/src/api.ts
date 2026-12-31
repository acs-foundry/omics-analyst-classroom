// Cliente de la API local de Omics-analyst.

export type Json = Record<string, unknown>;

export interface Project {
  organism: string;
  sensitivity: string;
  blocks: Record<string, { layer: string; prior_state: { proposed: string; confirmed: boolean }; n_features: number; n_samples: number }>;
  tables?: { source: string; confirmed: boolean; roles: Record<string, string | string[] | { n: number; block: string; columns: string[] }> }[];
}

export interface Issue {
  type: string;
  message?: string;
  [k: string]: unknown;
}

export interface Validation {
  valid: boolean;
  issues: Issue[];
  warnings: Issue[];
}

export interface Step {
  id: string;
  module: string;
  input?: string;
  params: Json;
}

export interface Recipe {
  seed: number;
  style?: { preset: string; palette: string; theme?: string };
  steps: Step[];
}

export interface JsonSchema {
  type?: string;
  properties?: Record<string, JsonSchema>;
  required?: string[];
  enum?: string[];
  default?: unknown;
  minimum?: number;
  maximum?: number;
  description?: string;
  items?: JsonSchema;
}

export type AnalystDomain = "oa" | "la" | "ma";

export interface ModuleUiMeta {
  section?: string;
  view?: string;
  figure?: string;
  result?: string;
  summary?: string;
  omit_block?: boolean;
  no_feature_view?: boolean;
  table_columns?: string[];
  sort_by?: string;
  sort_desc?: boolean;
  help?: string;
  kb_commit?: boolean;
}

export interface ModuleValidationMeta {
  status?: "" | "experimental" | "validated";
  reference?: string;
  report?: string;
  date?: string;
}

export interface ModuleInfo {
  id: string;
  version?: string;
  title: string;
  layers?: string[];
  domain?: string[];
  runtime?: "r" | "python";
  lifecycle?: "active" | "experimental" | "deprecated" | "retired";
  validation?: ModuleValidationMeta;
  replaced_by?: string;
  source?: "builtin" | "local";
  ui?: ModuleUiMeta;
  params: JsonSchema;
  outputs?: { name: string; type: string; columns?: string[] }[];
  citations?: string[];
}

export interface ProjectMeta {
  name: string;
  domain: AnalystDomain;
  organism: string;
  sensitivity: string;
  data_tier?: string;
}

export interface Summary {
  domain?: AnalystDomain;
  organism: string;
  sensitivity: string;
  data_tier?: string;
  blocks: { name: string; layer: string; n_features: number; n_samples: number; missing_pct: number; zeros: number; prior_state: string; prior_confirmed: boolean }[];
  inputs?: string[];
  groups: Record<string, number>;
  qc: number;
  blank: number;
  unlabeled?: number;
  design_columns?: Record<string, string[]>;
  roles_confirmed: boolean;
  clinical: string[];
  checks: { level: "ok" | "warn" | "info"; text: string }[];
}

export interface Hydration {
  name: string;
  summary: Summary;
  recipe: Recipe;
  latest_run: string | null;
  runs_count: number;
  done_steps: string[];
  step_modules: Record<string, string>;
  manifest: Json | null;
}

export interface ResultTable {
  columns: string[];
  rows: unknown[][];
  n: number;
}

export interface HubHypothesis {
  id: string;
  statement: string;
  status: string;
  target_symbols: string[];
  evidence_refs: string[];
  updated_utc: string;
}

export interface DmtaRecord {
  cycle_id: string;
  candidate_name: string;
  modality: string;
  design_tool: string;
  metric: string;
  predicted_value: number | null;
  measured_value: number | null;
  outcome: string;
  run_ref: string;
  notes: string;
  recorded_utc: string;
}

export interface HubCampaign {
  id: string;
  title: string;
  disease: string;
  species: string;
  status: string;
  created_utc: string;
  updated_utc: string;
  hypotheses: HubHypothesis[];
  dmta_cycles: DmtaRecord[];
}

export interface HubStateResponse {
  hub_state_path: string;
  schema_version: string;
  campaigns: HubCampaign[];
  mounted_kb_packs: number;
  mounted_studies: number;
  registered_tools: { tool_id: string; is_private: boolean; binary_path: string }[];
  desktop_apps?: { id: string; label: string; available: boolean }[];
}

export interface KbMetaEntry {
  entity_symbol: string;
  k_studies: number;
  n_up: number;
  n_down: number;
  pooled_log2_fc: number;
  ci_low: number;
  ci_high: number;
  i2_pct: number;
  consistency_pct: number;
  contradiction: boolean;
  contradiction_note: string;
  species: string[];
  specimens: string[];
  layers: string[];
  study_ids: string[];
}

export interface KbMetaReport {
  scope: string;
  min_studies: number;
  total_entities: number;
  contradiction_count: number;
  entries: KbMetaEntry[];
}

export interface GeneratedDossier {
  campaign_id: string;
  md_path: string;
  json_path: string;
  n_hypotheses: number;
  n_dmta_cycles: number;
  n_negative_results: number;
  n_targets_queried: number;
  markdown_preview: string;
}

async function req<T>(path: string, init?: RequestInit): Promise<T> {
  const r = await fetch(path, init);
  if (!r.ok) {
    let detail = r.statusText;
    try {
      const j = await r.json();
      detail = typeof j.detail === "string" ? j.detail : JSON.stringify(j.detail);
    } catch {
      /* respuesta sin JSON */
    }
    throw new Error(detail);
  }
  return (await r.json()) as T;
}

const json = (method: string, body: unknown): RequestInit => ({
  method,
  headers: { "Content-Type": "application/json" },
  body: JSON.stringify(body),
});

export interface ProfileParamLimit {
  max?: number;
  default?: number;
  max_items?: number;
  max_value?: number;
}

export interface ProfileKbInfo {
  available: boolean;
  reason?: string;
  collections?: { id: string; n: number }[];
  edge_sources?: string[];
}

export interface ProfileInfo {
  active: boolean;
  id: string | null;
  title: string;
  modules?: string[];
  formats?: string[];
  layers?: string[];
  limits?: {
    max_upload_bytes?: number;
    allowed_extensions?: string[];
    max_samples?: number;
    max_features?: number;
    max_projects_per_session?: number;
    max_session_bytes?: number;
    max_active_jobs_per_session?: number;
    max_queue_size?: number;
    job_timeout_s?: number;
    worker_pool_size?: number;
    worker_memory_gb?: number;
    session_ttl_hours?: number;
  };
  param_limits?: Record<string, Record<string, ProfileParamLimit>>;
  kb?: ProfileKbInfo;
}

export const api = {
  profile: () => req<ProfileInfo>("/api/profile"),
  projects: () => req<string[]>("/api/projects"),
  projectsMeta: (domain = "") => req<ProjectMeta[]>(`/api/projects-meta${domain ? `?domain=${encodeURIComponent(domain)}` : ""}`),
  catalog: (domain = "", includeExperimental = false, includeDeprecated = false) => {
    const p = new URLSearchParams();
    if (domain) p.set("domain", domain);
    if (includeExperimental) p.set("include_experimental", "true");
    if (includeDeprecated) p.set("include_deprecated", "true");
    const qs = p.toString();
    return req<ModuleInfo[]>(`/api/catalog${qs ? `?${qs}` : ""}`);
  },
  createProject: (name: string, organism: string, sensitivity: string, data_tier?: string, domain: AnalystDomain = "oa") =>
    req<Json>("/api/projects", json("POST", data_tier ? { name, organism, sensitivity, data_tier, domain } : { name, organism, sensitivity, domain })),
  project: (name: string) => req<Project>(`/api/projects/${name}`),
  upload: (name: string, file: File, fields: Record<string, string>) => {
    const fd = new FormData();
    fd.append("file", file);
    Object.entries(fields).forEach(([k, v]) => fd.append(k, v));
    return req<Json>(`/api/projects/${name}/files`, { method: "POST", body: fd });
  },
  uploadRawInput: (name: string, file: File) => {
    const fd = new FormData();
    fd.append("file", file);
    return req<{ file: string; size_bytes: number }>(`/api/projects/${name}/raw-input`, { method: "POST", body: fd });
  },
  confirmRoles: (name: string, body: { columns?: Record<string, string>; prior_state?: Record<string, string>; confirm_all?: boolean }) =>
    req<Json>(`/api/projects/${name}/roles/confirm`, json("POST", body)),
  validate: (name: string) => req<Validation>(`/api/projects/${name}/validate`),
  summary: (name: string) => req<Summary>(`/api/projects/${name}/summary`),
  recipe: (name: string) => req<Recipe>(`/api/projects/${name}/recipe`),
  samples: (name: string) => req<{ sample_id: string; group: string }[]>(`/api/projects/${name}/samples`),
  features: (name: string, q: string) => req<{ block: string; feature_id: string }[]>(`/api/projects/${name}/features?q=${encodeURIComponent(q)}`),
  deleteStep: (name: string, id: string) => req<Json>(`/api/projects/${name}/steps/${id}`, { method: "DELETE" }),
  upsertStep: (name: string, id: string, module: string, params: Json, input?: string) =>
    req<{ job: string }>(`/api/projects/${name}/steps/${id}`, json("PUT", input ? { module, params, input } : { module, params })),
  recipeTemplates: () => req<{ id: string; title: string }[]>("/api/recipes"),
  recipeTemplate: (id: string) => req<Recipe>(`/api/recipes/${id}`),
  saveRecipe: (name: string, recipe: Recipe) => req<Json>(`/api/projects/${name}/recipe`, json("PUT", recipe)),
  module: (id: string) => req<ModuleInfo>(`/api/modules/${id}`),
  styles: () => req<{ presets: string[]; palettes: string[] }>("/api/styles"),
  startRun: (name: string) => req<{ job: string }>(`/api/projects/${name}/runs`, json("POST", {})),
  manifest: (name: string, run: string) => req<Json>(`/api/projects/${name}/runs/${run}/manifest`),
  result: (name: string, run: string, file: string, limit?: number) =>
    req<ResultTable>(`/api/projects/${name}/runs/${run}/results/${file}${limit ? `?limit=${limit}` : ""}`),
  runs: (name: string) => req<{ run_id: string; created: string }[]>(`/api/projects/${name}/runs`),
  figureUrl: (name: string, run: string, file: string) => `/api/projects/${name}/runs/${run}/figures/${file}`,
  featureView: (name: string, run: string, id: string) =>
    req<{ sample_id: string; group: string; original: number; normalized: number | null }[]>(`/api/projects/${name}/runs/${run}/feature/${encodeURIComponent(id)}`),
  csvUrl: (name: string, run: string, file: string) => `/api/projects/${name}/runs/${run}/results/${file}/csv`,
  render: (name: string, run: string, body: { step: string; figure: string; format: string; dpi: number; width_mm: number; preset?: string; palette?: string }) =>
    req<{ file: string }>(`/api/projects/${name}/runs/${run}/render`, json("POST", body)),
  pasteTable: (name: string, body: { text: string; filename?: string; layer: string; format: string; orientation?: string; block?: string; raw_only?: boolean }) =>
    req<Json>(`/api/projects/${name}/paste`, json("POST", body)),
  loadDemo: (name: string, demo_id: string) =>
    req<{ demo_id: string; summary: Summary }>(`/api/projects/${name}/demo`, json("POST", { demo_id })),
  hydration: (name: string) => req<Hydration>(`/api/projects/${name}/hydration`),
  openPathcraft: (name: string, run: string, body: { contrast: string; step: string; organ: string; analyze?: boolean; steps?: string[]; edges?: boolean }) =>
    req<{ launched: boolean; bundle: string; file: string; has_vip: boolean }>(`/api/projects/${name}/runs/${run}/open-pathcraft`, json("POST", body)),
  commitCraftbioKb: (
    name: string,
    run: string,
    body: {
      mode: string;
      study_id: string;
      title: string;
      preset: string;
      accession: string;
      contrast: string;
      step: string;
      organ: string;
      disease: string;
      comorbidities: string;
      dry_run: boolean;
    },
  ) => req<Json>(`/api/projects/${name}/runs/${run}/craftbio-kb`, json("POST", body)),
  vectorcraftPackUrl: (name: string, run: string) => `/api/projects/${name}/runs/${run}/vectorcraft-pack`,
  kbOntology: () => req<Json>("/api/craftbio/kb/ontology"),
  kbMetric: (metric_id: string, scope?: string, max_rows = 200) =>
    req<Json>("/api/craftbio/kb/metric", json("POST", scope ? { metric_id, scope, max_rows } : { metric_id, max_rows })),
  kbSql: (query: string, scope = "all", max_rows = 200) =>
    req<Json>("/api/craftbio/kb/sql", json("POST", { query, scope, max_rows })),
  kbAudit: (limit = 20) => req<Json>(`/api/craftbio/kb/audit?limit=${limit}`),
  kbLiterature: (q: string, coleccion = "", fuente = "", limit = 12) => {
    const p = new URLSearchParams({ q, limit: String(limit) });
    if (coleccion) p.set("coleccion", coleccion);
    if (fuente) p.set("fuente", fuente);
    return req<Json>(`/api/craftbio/literature?${p.toString()}`);
  },
  hubState: () => req<HubStateResponse>("/api/craftbio/hub/state"),
  hubCreateCampaign: (body: { id: string; title: string; disease: string; species: string; status: string }) =>
    req<Json>("/api/craftbio/hub/campaigns", json("POST", body)),
  hubAddHypothesis: (body: { campaign: string; statement: string; status: string; targets: string; evidence: string }) =>
    req<Json>("/api/craftbio/hub/hypotheses", json("POST", body)),
  hubLogDmta: (body: {
    campaign: string;
    candidate: string;
    modality: string;
    tool: string;
    metric: string;
    predicted?: number | null;
    measured?: number | null;
    outcome: string;
    run_ref: string;
    notes: string;
  }) => req<Json>("/api/craftbio/hub/dmta", json("POST", body)),
  hubMeta: (body: { scope: string; min_studies: number; filter?: string; limit?: number }) =>
    req<KbMetaReport>("/api/craftbio/hub/meta", json("POST", body)),
  hubDossier: (campaign: string, scope = "all") =>
    req<GeneratedDossier>("/api/craftbio/hub/dossier", json("POST", { campaign, scope })),
  hubLaunch: (app: string) => req<{ launched: boolean; app: string; label: string }>("/api/craftbio/hub/launch", json("POST", { app })),
  commitLabKb: (name: string, run: string, body: { step: string; study_id: string; title: string; notes: string }) =>
    req<{ saved: boolean; path: string; study_id: string; n_tables: number; card_sha256: string; result_sha256: string; staging: boolean }>(
      `/api/projects/${name}/runs/${run}/lab-kb`,
      json("POST", body),
    ),
};

// Sigue un trabajo por SSE y resuelve con el run_id (o rechaza con el error del motor).
export function followJob(job: string, onEvent?: (ev: Json) => void): Promise<string> {
  return new Promise((resolve, reject) => {
    const es = new EventSource(`/api/jobs/${job}/events`);
    es.onmessage = (m) => {
      const ev = JSON.parse(m.data) as Json;
      onEvent?.(ev);
      if (ev.event === "finished") {
        es.close();
        resolve(String(ev.run_id));
      } else if (ev.event === "failed") {
        es.close();
        reject(new Error(String(ev.error)));
      }
    };
    es.onerror = () => {
      es.close();
      reject(new Error("Se perdió la conexión con el servidor."));
    };
  });
}
