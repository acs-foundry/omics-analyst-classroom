import { useCallback, useEffect, useMemo, useState } from "react";
import { api, type AnalystDomain, type ModuleInfo, type ProjectMeta } from "../api";
import { ErrorBox } from "../components/ErrorBox";
import { MicroscopeIcon } from "../components/MicroscopeIcon";
import { RootPicker } from "../components/RootPicker";
import { SchemaAnalysisPage } from "../components/SchemaAnalysisPage";
import { DownloadPage } from "./Download";
import { RecipePage } from "./RecipePage";
import { RunsPage } from "./RunsPage";

const DOMAIN_META: Record<Exclude<AnalystDomain, "oa">, { title: string; subtitle: string; defaultOrg: string; defaultTier: string; layer: string }> = {
  la: {
    title: "Lab Analyst (la)",
    subtitle: "Diseño experimental preclínico/wet-lab, bioensayos (4PL/IC50, ELISA, qPCR, WB, PK NCA), estadística tipo Prism e histología/imagen cuantitativa.",
    defaultOrg: "mouse",
    defaultTier: "internal_preclinical",
    layer: "bioensayo",
  },
  ma: {
    title: "Med Analyst (ma)",
    subtitle: "Diseño clínico, Tabla 1, supervivencia (KM/Cox/Fine-Gray), ROC binaria/calibración/DCA, longitudinal (lme4/lmerTest), Propensity Score (MatchIt), meta-análisis (metafor) y radiómica.",
    defaultOrg: "human",
    defaultTier: "clinical_anon_l2",
    layer: "clinica",
  },
};

export function DomainWorkspace({
  domain,
  initialModule = null,
}: {
  domain: Exclude<AnalystDomain, "oa">;
  initialModule?: string | null;
}) {
  const cfg = DOMAIN_META[domain];
  const [projects, setProjects] = useState<ProjectMeta[]>([]);
  const [catalog, setCatalog] = useState<ModuleInfo[]>([]);
  const [showExp, setShowExp] = useState(false);
  const [modFilter, setModFilter] = useState("");
  const [project, setProject] = useState<string | null>(null);
  const [activeMod, setActiveMod] = useState<string>("setup");
  const [done, setDone] = useState<Set<string>>(new Set());

  // Setup state
  const [newName, setNewName] = useState("");
  const [org, setOrg] = useState(cfg.defaultOrg);
  const [tier, setTier] = useState(cfg.defaultTier);
  const [inputs, setInputs] = useState<string[]>([]);
  const [file, setFile] = useState<File | null>(null);
  const [pasteText, setPasteText] = useState("");
  const [pasteName, setPasteName] = useState(domain === "la" ? "assay_data.tsv" : "clinical_cohort.tsv");
  const [busy, setBusy] = useState(false);
  const [error, setError] = useState<string | null>(null);

  const loadMeta = useCallback(() => {
    api.projectsMeta(domain).then(setProjects).catch(() => setProjects([]));
    api.catalog(domain, showExp, false).then(setCatalog).catch(() => setCatalog([]));
  }, [domain, showExp]);

  useEffect(() => {
    setProject(null);
    setActiveMod("setup");
    setDone(new Set());
    setOrg(cfg.defaultOrg);
    setTier(cfg.defaultTier);
    loadMeta();
  }, [domain, cfg.defaultOrg, cfg.defaultTier, loadMeta]);

  useEffect(() => {
    if (!project) return;
    api.summary(project).then((s) => setInputs(s.inputs ?? [])).catch(() => setInputs([]));
    api.hydration(project).then((h) => setDone(new Set(h.done_steps))).catch(() => undefined);
    if (initialModule && catalog.some((m) => m.id === initialModule)) {
      setActiveMod(initialModule);
    }
  }, [project, initialModule, catalog]);

  const sections = useMemo(() => {
    const q = modFilter.trim().toLowerCase();
    const map = new Map<string, ModuleInfo[]>();
    for (const m of catalog) {
      if (q && !`${m.title} ${m.id} ${m.ui?.section ?? ""}`.toLowerCase().includes(q)) continue;
      const sec = m.ui?.section || "Modules";
      const arr = map.get(sec) ?? [];
      arr.push(m);
      map.set(sec, arr);
    }
    return [...map.entries()];
  }, [catalog, modFilter]);

  const createQuickDemo = async () => {
    const demoName = `${domain}_demo_${new Date().toISOString().slice(11, 19).replace(/:/g, "")}`;
    setError(null);
    setBusy(true);
    try {
      const sens = domain === "ma" ? "clinical" : "internal";
      await api.createProject(demoName, cfg.defaultOrg, sens, cfg.defaultTier, domain);
      setProject(demoName);
      loadMeta();
      const firstMod = initialModule && catalog.some((m) => m.id === initialModule) ? initialModule : catalog[0]?.id;
      if (firstMod) setActiveMod(firstMod);
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  const createProj = async () => {
    setError(null);
    setBusy(true);
    try {
      const sens = tier === "clinical_anon_l2" ? "clinical" : "internal";
      await api.createProject(newName.trim(), org, sens, tier, domain);
      setProject(newName.trim());
      setNewName("");
      loadMeta();
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  const uploadFile = async () => {
    if (!project || !file) return;
    setBusy(true);
    setError(null);
    try {
      await api.uploadRawInput(project, file);
      const s = await api.summary(project);
      setInputs(s.inputs ?? []);
      setFile(null);
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  const submitPaste = async () => {
    if (!project || !pasteText.trim()) return;
    setBusy(true);
    setError(null);
    try {
      await api.pasteTable(project, {
        text: pasteText,
        filename: pasteName.trim() || "table.tsv",
        layer: cfg.layer,
        format: "table",
        raw_only: true,
      });
      const s = await api.summary(project);
      setInputs(s.inputs ?? []);
      setPasteText("");
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  const selectedMod = catalog.find((m) => m.id === activeMod) ?? null;

  return (
    <div className="mx-auto grid max-w-[1500px] gap-6 px-4 py-5 md:grid-cols-[250px_1fr]" data-testid={`workspace-${domain}`}>
      <aside className="md:sticky md:top-16 md:self-start">
        <div className="card p-3">
          <div className="mb-2 flex items-center justify-between px-2">
            <div className="flex items-center gap-2">
              <MicroscopeIcon suite={domain} size={22} />
              <span className="text-xs font-semibold uppercase tracking-wide text-accent">{cfg.title}</span>
            </div>
            <label className="flex items-center gap-1 text-[11px] text-muted" title="Mostrar módulos experimentales / plugins">
              <input type="checkbox" checked={showExp} onChange={(e) => setShowExp(e.target.checked)} /> Exp
            </label>
          </div>
          <input
            type="search"
            className="field mb-2 py-1 text-xs"
            placeholder="Filtrar módulos…"
            value={modFilter}
            onChange={(e) => setModFilter(e.target.value)}
          />
          <button
            className={`mb-1 flex w-full items-center justify-between rounded-lg px-2 py-1.5 text-left text-sm ${activeMod === "setup" ? "bg-accent text-accent-ink" : "hover:bg-elevated"}`}
            onClick={() => setActiveMod("setup")}
          >
            <span>Project &amp; Data</span>
            {project && <span className="text-[11px] opacity-80">{project}</span>}
          </button>

          {sections.map(([sec, mods]) => (
            <div key={sec} className="mb-1">
              <div className="px-2 pb-1 pt-2 text-xs font-semibold uppercase tracking-wide text-muted">{sec}</div>
              {mods.map((m) => (
                <button
                  key={m.id}
                  data-testid={`nav-${m.id}`}
                  disabled={!project}
                  onClick={() => setActiveMod(m.id)}
                  className={`flex w-full items-center justify-between rounded-lg px-2 py-1.5 pl-4 text-left text-sm transition ${
                    activeMod === m.id ? "bg-accent text-accent-ink" : "hover:bg-elevated"
                  } disabled:opacity-40`}
                >
                  <span className="truncate">{m.title}</span>
                  <span className="ml-1.5 flex shrink-0 items-center gap-1">
                    {m.validation?.status === "experimental" && (
                      <span
                        data-testid={`nav-val-${m.id}`}
                        className={`rounded px-1 py-0.5 text-[9px] font-medium uppercase ${
                          activeMod === m.id ? "bg-accent-ink/20 text-accent-ink" : "border border-warn/40 text-warn"
                        }`}
                        title="Experimental: pendiente de validación numérica"
                      >
                        experimental
                      </span>
                    )}
                    {done.has(m.id) && activeMod !== m.id && <span className="text-ok">✓</span>}
                  </span>
                </button>
              ))}
            </div>
          ))}

          <div className="mt-2 border-t border-line pt-2">
            <div className="px-2 pb-1 text-xs font-semibold uppercase tracking-wide text-muted">Results</div>
            {(["download", "recipe", "runs"] as const).map((r) => (
              <button
                key={r}
                disabled={!project}
                onClick={() => setActiveMod(r)}
                className={`flex w-full rounded-lg px-2 py-1.5 pl-4 text-left text-sm capitalize ${
                  activeMod === r ? "bg-accent text-accent-ink" : "hover:bg-elevated"
                } disabled:opacity-40`}
              >
                {r}
              </button>
            ))}
          </div>
        </div>
      </aside>

      <main className="min-w-0 grid gap-6 content-start">
        {activeMod === "setup" && (
          <>
            <RootPicker onChange={loadMeta} />
            <section className="hero-card">
              <div className="flex flex-wrap items-center justify-between gap-3">
                <div className="flex items-center gap-3.5">
                  <MicroscopeIcon suite={domain} size={46} />
                  <div>
                    <h1 className="text-xl font-semibold tracking-tight">{cfg.title}</h1>
                    <p className="mt-0.5 text-sm text-muted">{cfg.subtitle}</p>
                  </div>
                </div>
                <button
                  type="button"
                  data-testid={`quick-demo-${domain}`}
                  className="btn-ghost py-1.5 text-xs"
                  disabled={busy}
                  onClick={() => void createQuickDemo()}
                >
                  ⚡ Abrir proyecto demo
                </button>
              </div>
              <div className="mt-4 grid gap-4 lg:grid-cols-2">
                <div className="grid gap-3">
                  <div>
                    <label className="label" htmlFor="dom-pname">New {domain.toUpperCase()} project</label>
                    <input id="dom-pname" className="field" placeholder="e.g. mis1_ic50_pk o rapid2_cox" value={newName} onChange={(e) => setNewName(e.target.value)} />
                  </div>
                  <div className="grid grid-cols-2 gap-3">
                    <div>
                      <label className="label" htmlFor="dom-org">Organism</label>
                      <select id="dom-org" className="field" value={org} onChange={(e) => setOrg(e.target.value)}>
                        <option value="human">Human</option>
                        <option value="mouse">Mouse</option>
                        <option value="pig">Pig</option>
                        <option value="rat">Rat</option>
                        <option value="other">Other</option>
                      </select>
                    </div>
                    <div>
                      <label className="label" htmlFor="dom-tier">Privacy / KB Tier</label>
                      <select id="dom-tier" className="field" value={tier} onChange={(e) => setTier(e.target.value)}>
                        <option value="internal_preclinical">Preclinical / Internal (L2)</option>
                        <option value="public_repository_l1">Public / Literature (L1)</option>
                        <option value="clinical_anon_l2">Clinical Anonymized (Regla 24)</option>
                      </select>
                    </div>
                  </div>
                  <button className="btn-primary w-fit" disabled={!newName.trim() || busy} onClick={createProj}>Create project</button>
                </div>
                <div>
                  <div className="label">Open existing {domain.toUpperCase()} project ({projects.length})</div>
                  {projects.length === 0 && <p className="text-sm text-muted">No hay proyectos de este dominio todavía.</p>}
                  <div className="flex flex-wrap gap-2">
                    {projects.map((p) => (
                      <button
                        key={p.name}
                        className={project === p.name ? "btn-primary py-1.5 text-xs" : "btn-ghost py-1.5 text-xs"}
                        onClick={() => setProject(p.name)}
                      >
                        {p.name} ({p.organism})
                      </button>
                    ))}
                  </div>
                </div>
              </div>
              <ErrorBox error={error} />
            </section>

            {project && (
              <section className="card">
                <h2 className="mb-1 text-base font-semibold">Input files &amp; tables for <b>{project}</b></h2>
                <p className="mb-3 text-xs text-muted">
                  Opcional para módulos de diseño (potencia, aleatorización, placas). Para bioensayos, clínica, QuPath/Fiji o radiómica, sube o pega la tabla aquí.
                </p>
                {inputs.length > 0 && (
                  <div className="mb-3 flex flex-wrap gap-1.5">
                    {inputs.map((f) => <span key={f} className="chip font-mono text-xs">{f}</span>)}
                  </div>
                )}
                <div className="grid gap-4 lg:grid-cols-2">
                  <div className="grid gap-2">
                    <div className="label">Upload CSV / TSV / XLSX / GeoJSON</div>
                    <div className="flex flex-wrap gap-2">
                      <input type="file" className="field flex-1" accept=".csv,.tsv,.txt,.xlsx,.geojson,.json,.zip" onChange={(e) => setFile(e.target.files?.[0] ?? null)} />
                      <button className="btn-primary py-1.5" disabled={!file || busy} onClick={uploadFile}>Upload</button>
                    </div>
                  </div>
                  <div className="grid gap-2">
                    <div className="flex items-center justify-between gap-2">
                      <span className="label mb-0">Paste TSV / CSV table</span>
                      <input className="field w-44 py-1 text-xs" value={pasteName} onChange={(e) => setPasteName(e.target.value)} />
                    </div>
                    <textarea className="field min-h-24 font-mono text-xs" placeholder="Pegar desde Excel/LibreOffice…" value={pasteText} onChange={(e) => setPasteText(e.target.value)} />
                    <button className="btn-ghost w-fit py-1.5 text-xs" disabled={!pasteText.trim() || busy} onClick={submitPaste}>Save pasted table</button>
                  </div>
                </div>
              </section>
            )}
          </>
        )}

        {project && selectedMod && (
          <SchemaAnalysisPage
            key={`${project}-${selectedMod.id}`}
            mod={selectedMod}
            project={project}
            onDone={() => setDone((d) => new Set(d).add(selectedMod.id))}
          />
        )}
        {project && activeMod === "download" && <DownloadPage project={project} />}
        {project && activeMod === "recipe" && <RecipePage project={project} />}
        {project && activeMod === "runs" && <RunsPage project={project} />}
      </main>
    </div>
  );
}
