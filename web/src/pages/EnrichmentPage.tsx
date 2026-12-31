import Plotly from "plotly.js-dist-min";
import { useEffect, useMemo, useRef, useState } from "react";
import { api, followJob, type ResultTable, type Step, type Summary } from "../api";
import { ErrorBox, Help } from "../components/ErrorBox";
import { CraftbioExportPanel } from "../components/CraftbioExportPanel";
import { useProfile } from "../profile";

// Enrichment analysis (T25): ORA, GSEA o MSEA con la KB de PathCraft sobre un diferencial ya hecho. Crea dos pasos:
// «idmap» (id_mapping, colgando del diferencial) y «enrich» (colgando de idmap).
const DE_MODULES: Record<string, string> = {
  de_limma: "Volcano / limma", de_design: "Linear model", de_counts: "Differential expression (counts)",
  de_dream: "dream", ttest: "T-test",
};
const DEFAULT_COLLECTIONS = ["Reactome", "GO-BP", "MSigDB-Hallmark"];
const MSEA_COLLECTIONS = ["RaMP-SMPDB", "RaMP-KEGG", "Reactome"];

export function EnrichmentPage({ project, onDone }: { project: string; onDone: () => void }) {
  const profile = useProfile();
  const [summary, setSummary] = useState<Summary | null>(null);
  const [deSteps, setDeSteps] = useState<Step[]>([]);
  const [kb, setKb] = useState<{ available: boolean; reason?: string; collections?: { id: string; n: number }[] } | null>(null);
  const [from, setFrom] = useState("");
  const [contrast, setContrast] = useState("");
  const [contrasts, setContrasts] = useState<string[]>([]);
  type Method = "ora" | "gsea" | "msea" | "gsva" | "collectri" | "progeny" | "topology" | "network";
  const [edges, setEdges] = useState<ResultTable | null>(null);
  const [method, setMethod] = useState<Method>("ora");
  const [figure, setFigure] = useState<string | null>(null);
  const [collections, setCollections] = useState<Set<string>>(new Set(DEFAULT_COLLECTIONS));
  const [species, setSpecies] = useState("auto");
  const [ambiguous, setAmbiguous] = useState("drop");
  const [direction, setDirection] = useState("both");
  const [fdr, setFdr] = useState(0.05);
  const [busy, setBusy] = useState(false);
  const [error, setError] = useState<string | null>(null);
  const [runId, setRunId] = useState<string | null>(null);
  const [table, setTable] = useState<ResultTable | null>(null);
  const [mapping, setMapping] = useState<Record<string, number> | null>(null);
  const [warnings, setWarnings] = useState<string[]>([]);
  const plot = useRef<HTMLDivElement>(null);

  useEffect(() => {
    api.summary(project).then(setSummary).catch((e) => setError(e.message));
    api.recipe(project).then((r) => {
      const de = r.steps.filter((s) => s.module in DE_MODULES);
      setDeSteps(de);
      if (de.length) setFrom((f) => f || de[de.length - 1].id);
    }).catch(() => undefined);
    if (profile.active) {
      const k = profile.kb ?? { available: false, reason: "KB de Classroom no disponible.", collections: [] };
      setKb(k);
      const colls = k.collections ?? [];
      setCollections(new Set(colls.map((c) => c.id)));
    } else {
      fetch("/api/kb").then((r) => r.json()).then((k) => {
        setKb(k);
        const have = new Set((k.collections ?? []).map((c: { id: string }) => c.id));
        const ok = DEFAULT_COLLECTIONS.filter((w) => have.has(w));
        setCollections(new Set(ok.length ? ok : (k.collections ?? []).slice(0, 1).map((c: { id: string }) => c.id)));
      }).catch(() => setKb({ available: false }));
    }
  }, [project, profile]);

  const block = useMemo(() => {
    const st = deSteps.find((s) => s.id === from);
    return String((st?.params as Record<string, unknown> | undefined)?.block ?? summary?.blocks[0]?.name ?? "");
  }, [deSteps, from, summary]);
  const isMetabolomics = summary?.blocks.find((b) => b.name === block)?.layer === "metabolomica";

  // contrastes disponibles: los del último run del diferencial elegido
  useEffect(() => {
    if (!from) return;
    api.runs(project).then(async (runs) => {
      for (const r of runs.slice(0, 10)) {
        try {
          const mod = deSteps.find((s) => s.id === from)?.module;
          const t = await api.result(project, r.run_id, `${from}__${mod === "ttest" ? "ttest" : "de"}.parquet`, 100000);
          const i = t.columns.indexOf("contrast");
          const cs = i >= 0 ? [...new Set(t.rows.map((x) => String(x[i])))] : [""];
          setContrasts(cs);
          setContrast((c) => (cs.includes(c) ? c : cs[0]));
          return;
        } catch {
          // este run no tiene ese diferencial: se prueba el anterior
        }
      }
      setContrasts([""]);
    }).catch(() => undefined);
  }, [project, from, deSteps]);

  const submit = async () => {
    setBusy(true);
    setError(null);
    try {
      const j1 = await api.upsertStep(project, "idmap", "id_mapping", { block, species }, from);
      await followJob(j1.job);
      const mod = ({ ora: "enrich_ora", gsea: "enrich_gsea", msea: "enrich_msea", gsva: "gsva", collectri: "tf_activity",
        progeny: "tf_activity", topology: "pathway_topology", network: "subnetwork" } as const)[method];
      let params: Record<string, unknown> = { block, from, contrast, ambiguous, collections: [...collections] };
      if (method === "ora" || method === "msea") Object.assign(params, { direction, fdr });
      if (method === "gsva") params = { block, ambiguous, collections: [...collections] };
      if (method === "collectri" || method === "progeny") params = { block, from, contrast, ambiguous, network: method };
      if (method === "topology") {
        params = { block, from, contrast, ambiguous, fdr, collections: [...collections] };
        if (profile.active && profile.kb?.edge_sources?.length) params.databases = profile.kb.edge_sources;
      }
      if (method === "network") {
        params = { block, from, contrast, ambiguous, fdr, neighbors };
        if (profile.active && profile.kb?.edge_sources?.length) params.databases = profile.kb.edge_sources;
      }
      const run = await followJob((await api.upsertStep(project, "enrich", mod, params, "idmap")).job);
      const man = (await api.manifest(project, run)) as unknown as { steps: { id: string; warnings?: string[] }[] };
      setWarnings(man.steps.filter((s) => s.id === "idmap" || s.id === "enrich").flatMap((s) => ([] as string[]).concat(s.warnings ?? [])));
      const file = { gsea: "gsea", gsva: "de", collectri: "activity", progeny: "activity", topology: "topology",
        network: "nodes" }[method as string] ?? "enrichment";
      setEdges(method === "network" ? await api.result(project, run, "enrich__edges.parquet", 1_000_000) : null);
      const t = await api.result(project, run, `enrich__${file}.parquet`);
      const figs = ((man.steps.find((s) => s.id === "enrich") as { figures?: Record<string, string[]> } | undefined)?.figures) ?? {};
      const svg = Object.values(figs).flat().find((f) => String(f).endsWith(".svg"));
      setFigure(svg ? String(svg).split("/").pop() ?? null : null);
      const m = await api.result(project, run, "idmap__id_mapping.parquet", 1_000_000);
      const fi = m.columns.indexOf("feature_id");
      const si = m.columns.indexOf("status");
      const per = new Map<string, string>();
      m.rows.forEach((r) => {
        const f = String(r[fi]);
        const s = String(r[si]);
        if (!per.has(f) || s === "ambiguous") per.set(f, s);
      });
      const counts: Record<string, number> = { mapped: 0, ambiguous: 0, unmapped: 0 };
      per.forEach((s) => (counts[s] = (counts[s] ?? 0) + 1));
      setMapping(counts);
      setTable(t);
      setRunId(run);
      onDone();
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  const activity = method === "gsva" || method === "collectri" || method === "progeny";
  const [neighbors, setNeighbors] = useState("none");
  const graph = method === "network";
  const rows = useMemo(() => {
    if (!table || activity || graph) return [];
    const i = (c: string) => table.columns.indexOf(c);
    return table.rows.map((r) => ({
      direction: i("direction") >= 0 ? String(r[i("direction")]) : "",
      coll: String(r[i("source_db")]), id: String(r[i("pathway_id")]), name: String(r[i("name")]),
      size: Number(r[i("size")]), overlap: i("overlap") >= 0 ? Number(r[i("overlap")]) : NaN,
      score: i("NES") >= 0 ? Number(r[i("NES")]) : i("impact") >= 0 ? Number(r[i("impact")]) : Number(r[i("ratio")]),
      p: Number(r[i("p")]), q: Number(r[i("q")]),
      members: String(r[i("members")] ?? r[i("leading_edge")] ?? ""),
    }));
  }, [table, activity, graph]);
  const actRows = useMemo(() => {
    if (!table || !activity) return [];
    const i = (c: string) => table.columns.indexOf(c);
    return table.rows.map((r) => (method === "gsva"
      ? { id: String(r[i("feature_id")]), name: String(r[i("name")]), score: Number(r[i("F")]), p: Number(r[i("P.Value")]), q: Number(r[i("adj.P.Val")]), cond: "" }
      : { id: String(r[i("source")]), name: String(r[i("source")]), score: Number(r[i("score")]), p: Number(r[i("p_value")]), q: Number(r[i("q_value")]), cond: String(r[i("condition")]) }));
  }, [table, activity, method]);

  useEffect(() => {
    const el = plot.current;
    if (!el || !rows.length) return;
    const css = getComputedStyle(document.documentElement);
    const ink = css.getPropertyValue("--ink").trim() || "#141824";
    const line = css.getPropertyValue("--line").trim() || "#e1e5ef";
    const top = [...rows].sort((a, b) => a.p - b.p).slice(0, 20).reverse();
    const label = (r: (typeof rows)[number]) => `${r.name.slice(0, 55)}${r.direction && r.direction !== "all" ? ` [${r.direction}]` : ""}`;
    const gsea = method === "gsea";
    if (method === "topology") {
      void Plotly.react(el, [{
        type: "scatter", mode: "markers", x: rows.map((r) => r.score), y: rows.map((r) => -Math.log10(r.p)),
        marker: { size: rows.map((r) => 6 + 3 * Math.sqrt(r.overlap || 0)), color: rows.map((r) => -Math.log10(r.p)),
          colorscale: [[0, "#FFF5D6"], [1, "#E64B35"]], line: { color: "#555", width: 0.5 } },
        text: rows.map((r) => `${r.name}<br>impact ${r.score.toFixed(2)} · hits ${r.overlap}/${r.size}<br>p ${r.p.toExponential(2)} · FDR ${r.q.toExponential(2)}`),
        hovertemplate: "%{text}<extra></extra>",
      }], {
        paper_bgcolor: "rgba(0,0,0,0)", plot_bgcolor: "rgba(0,0,0,0)",
        font: { family: "Inter Variable, system-ui, sans-serif", color: ink, size: 11 },
        xaxis: { title: { text: "Pathway impact" }, gridcolor: line, zerolinecolor: line },
        yaxis: { title: { text: "-log10(p)" }, gridcolor: line }, margin: { l: 56, r: 10, t: 20, b: 48 }, height: 520,
      }, { displaylogo: false, responsive: true, toImageButtonOptions: { format: "svg" } });
      return;
    }
    void Plotly.react(el, [{
      type: gsea ? "bar" : "scatter", mode: gsea ? undefined : "markers", orientation: gsea ? "h" : undefined,
      x: top.map((r) => r.score), y: top.map(label),
      marker: {
        color: top.map((r) => -Math.log10(Math.max(r.q, 1e-300))), colorscale: [[0, "#4DBBD5"], [1, "#E64B35"]],
        colorbar: { title: { text: "-log10 FDR" } }, size: gsea ? undefined : top.map((r) => 6 + 2 * Math.sqrt(r.overlap || 1)),
      },
      text: top.map((r) => `${r.name}<br>${r.coll} · ${r.id}<br>p ${r.p.toExponential(2)} · FDR ${r.q.toExponential(2)}`),
      hovertemplate: "%{text}<extra></extra>",
    }], {
      paper_bgcolor: "rgba(0,0,0,0)", plot_bgcolor: "rgba(0,0,0,0)",
      font: { family: "Inter Variable, system-ui, sans-serif", color: ink, size: 11 },
      xaxis: { title: { text: gsea ? "NES" : "Enrichment ratio (observed / expected)" }, gridcolor: line, zerolinecolor: line },
      yaxis: { automargin: true, gridcolor: line }, margin: { l: 10, r: 10, t: 20, b: 48 }, height: 560,
    }, { displaylogo: false, responsive: true, toImageButtonOptions: { format: "svg" } });
  }, [rows, method]);

  // subred interactiva: nodos con la posición calculada en el motor (determinista) y color por log2FC
  const net = useRef<HTMLDivElement>(null);
  useEffect(() => {
    const el = net.current;
    if (!el || !graph || !table || !edges) return;
    const i = (c: string) => table.columns.indexOf(c);
    const nodes = table.rows.map((r) => ({ s: String(r[i("symbol")]), x: Number(r[i("x")]), y: Number(r[i("y")]),
      lfc: r[i("logFC")] == null ? 0 : Number(r[i("logFC")]), seed: Boolean(r[i("seed")]), deg: Number(r[i("degree")]) }));
    const pos = new Map(nodes.map((n) => [n.s, n]));
    const ex: (number | null)[] = [];
    const ey: (number | null)[] = [];
    const ei = (c: string) => edges.columns.indexOf(c);
    edges.rows.forEach((e) => {
      const a = pos.get(String(e[ei("source")]));
      const b = pos.get(String(e[ei("target")]));
      if (a && b) ex.push(a.x, b.x, null), ey.push(a.y, b.y, null);
    });
    const lim = Math.max(1, ...nodes.map((n) => Math.abs(n.lfc)));
    const css = getComputedStyle(document.documentElement);
    const ink = css.getPropertyValue("--ink").trim() || "#141824";
    void Plotly.react(el, [
      { type: "scatter", mode: "lines", x: ex, y: ey, line: { color: "#B8BECC", width: 0.8 }, hoverinfo: "skip", showlegend: false },
      { type: "scatter", mode: "markers+text", x: nodes.map((n) => n.x), y: nodes.map((n) => n.y), text: nodes.map((n) => n.s),
        textposition: "top center", textfont: { size: 9, color: ink }, showlegend: false,
        marker: { size: nodes.map((n) => 8 + 2 * Math.sqrt(n.deg)), color: nodes.map((n) => n.lfc), cmin: -lim, cmax: lim,
          colorscale: [[0, "#3C5488"], [0.5, "#FFFFFF"], [1, "#E64B35"]], colorbar: { title: { text: "log2FC" } },
          symbol: nodes.map((n) => (n.seed ? "circle" : "square")), line: { color: "#333", width: 0.6 } },
        hovertemplate: "%{text}<extra></extra>" },
    ], {
      paper_bgcolor: "rgba(0,0,0,0)", plot_bgcolor: "rgba(0,0,0,0)", font: { family: "Inter Variable, system-ui, sans-serif", color: ink },
      xaxis: { visible: false }, yaxis: { visible: false }, margin: { l: 10, r: 10, t: 10, b: 10 }, height: 640, dragmode: "pan",
    }, { displaylogo: false, responsive: true, scrollZoom: true, toImageButtonOptions: { format: "svg" } });
  }, [graph, table, edges]);

  const allColls = kb?.collections ?? [];
  // solo bibliotecas que existen en la KB instalada (si ninguna de las propuestas existe, la primera disponible)
  const pickAvailable = (wanted: string[]) => {
    const have = new Set(allColls.map((c) => c.id));
    const ok = wanted.filter((w) => have.has(w));
    return new Set(ok.length ? ok : allColls.slice(0, 1).map((c) => c.id));
  };
  const toggle = (c: string) => {
    const n = new Set(collections);
    if (n.has(c)) n.delete(c);
    else n.add(c);
    setCollections(n);
  };

  if (kb && !kb.available) {
    const label = profile.active ? "La KB de Classroom" : "La KB de PathCraft";
    return <section className="card"><h2 className="mb-1 text-lg font-semibold">Enrichment analysis</h2><ErrorBox error={`${label} no está disponible: ${kb.reason ?? ""}`} /></section>;
  }
  const availableMethods: [string, string][] = profile.active
    ? ([
        ["ora", "Over-representation (ORA)"],
        ...(isMetabolomics ? [["msea", "Metabolite sets (MSEA)"]] : []),
        ["topology", "Pathway analysis with topology"],
        ["network", "Interaction subnetwork"],
      ] as [string, string][])
    : ([
        ["ora", "Over-representation (ORA)"],
        ["gsea", "Gene set enrichment (GSEA)"],
        ...(isMetabolomics ? [["msea", "Metabolite sets (MSEA)"]] : []),
        ["topology", "Pathway analysis with topology"],
        ["network", "Interaction subnetwork"],
        ["gsva", "Pathway activity per sample (GSVA)"],
        ...(!isMetabolomics ? [["collectri", "Transcription factor activity (CollecTRI)"], ["progeny", "Signaling pathway activity (PROGENy)"]] : []),
      ] as [string, string][]);
  return (
    <div className="grid gap-6">
      <section className="card">
        <h2 className="mb-1 text-lg font-semibold">Enrichment analysis</h2>
        <Help>
          {profile.active
            ? "Interpreta un diferencial ya hecho con la base de conocimiento docente de Classroom (ORA, MSEA, topología y subred)."
            : "Interpreta un diferencial ya hecho con la base de conocimiento local de PathCraft (Reactome, GO, Hallmark, RaMP…). ORA cuenta cuántos significativos caen en cada vía frente a lo esperado; GSEA usa la lista entera ordenada por el estadístico; MSEA es el ORA de metabolitos. Antes se traducen los identificadores a símbolos humanos (ratón, rata y cerdo vía ortólogos HCOP); lo ambiguo se informa y, por defecto, no entra."}
        </Help>
        {!deSteps.length && <p className="text-sm text-warn" data-testid="enr-need-de">Primero haz un análisis diferencial (Volcano, T-test, modelo lineal o Differential expression).</p>}
        <div className="grid gap-4 lg:grid-cols-3">
          <div>
            <label className="label" htmlFor="enr-from">Differential analysis</label>
            <select id="enr-from" data-testid="enr-from" className="field" value={from} onChange={(e) => setFrom(e.target.value)}>
              {deSteps.map((s) => <option key={s.id} value={s.id}>{DE_MODULES[s.module]} ({s.id})</option>)}
            </select>
            <label className="label mt-2" htmlFor="enr-contrast">Contrast</label>
            <select id="enr-contrast" data-testid="enr-contrast" className="field" value={contrast} onChange={(e) => setContrast(e.target.value)}>
              {contrasts.map((c) => <option key={c} value={c}>{c || "—"}</option>)}
            </select>
          </div>
          <div>
            <div className="label">Method</div>
            {availableMethods.map(([v, l]) => (
              <label key={v} className="flex items-center gap-2 text-sm">
                <input type="radio" name="enr-m" data-testid={`enr-${v}`} checked={method === v} onChange={() => {
                  setMethod(v as Method);
                  setCollections(pickAvailable(v === "msea" ? MSEA_COLLECTIONS : v === "gsva" ? ["MSigDB-Hallmark"] : DEFAULT_COLLECTIONS));
                }} /> {l}
              </label>
            ))}
            {method === "network" && (
              <select aria-label="Neighbors" data-testid="enr-neighbors" className="field mt-2 w-auto py-1 text-sm" value={neighbors} onChange={(e) => setNeighbors(e.target.value)}>
                <option value="none">Significant features only</option><option value="connectors">Add connecting neighbours</option>
              </select>
            )}
            {(method === "ora" || method === "msea" || method === "topology" || method === "network") && (
              <div className="mt-2 flex flex-wrap items-end gap-2 text-sm">
                <label className="flex items-center gap-1">FDR &lt; <input type="number" step={0.01} min={0.001} max={1} className="field w-20 py-1" value={fdr} onChange={(e) => setFdr(Number(e.target.value))} /></label>
                <select aria-label="Direction" className="field w-auto py-1" value={direction} onChange={(e) => setDirection(e.target.value)}>
                  <option value="both">Up and down separately</option><option value="all">All significant</option>
                  <option value="up">Up only</option><option value="down">Down only</option>
                </select>
              </div>
            )}
          </div>
          <div>
            <label className="label" htmlFor="enr-sp">Species (ID mapping)</label>
            <select id="enr-sp" data-testid="enr-species" className="field" value={species} onChange={(e) => setSpecies(e.target.value)}>
              <option value="auto">From the project</option><option value="human">Human</option><option value="mouse">Mouse (HCOP)</option>
              <option value="rat">Rat (HCOP)</option><option value="pig">Pig (HCOP)</option>
            </select>
            <label className="label mt-2" htmlFor="enr-amb">Ambiguous IDs</label>
            <select id="enr-amb" className="field" value={ambiguous} onChange={(e) => setAmbiguous(e.target.value)}>
              <option value="drop">Exclude (default)</option><option value="keep_first">Keep the first</option><option value="expand">Use all targets</option>
            </select>
          </div>
        </div>
        {method !== "collectri" && method !== "progeny" && method !== "network" && <div className="mt-4">
          <div className="label">{profile.active ? "Libraries (Classroom KB)" : "Libraries (PathCraft KB)"}</div>
          <div className="flex flex-wrap gap-x-4 gap-y-1 text-sm">
            {allColls.map((c) => (
              <label key={c.id} className="flex items-center gap-1">
                <input type="checkbox" data-testid={`enr-coll-${c.id}`} checked={collections.has(c.id)} onChange={() => toggle(c.id)} /> {c.id} <span className="text-xs text-muted">({c.n})</span>
              </label>
            ))}
          </div>
        </div>}
        <button data-testid="submit-enrich" className="btn-primary mt-4" disabled={busy || !summary || (method !== "gsva" && !from) || (method !== "collectri" && method !== "progeny" && method !== "network" && !collections.size)} onClick={submit}>{busy ? "Running…" : "Submit"}</button>
        <ErrorBox error={error} />
        {warnings.map((w, i) => <p key={i} className="mt-2 text-sm text-warn">⚠ {w}</p>)}
        {!profile.active && runId && <CraftbioExportPanel project={project} runId={runId} step={from} contrast={contrast} />}
      </section>
      {runId && table && activity && (
        <section className="card">
          <div className="mb-2 flex flex-wrap items-center gap-2 text-sm">
            {mapping && <span className="chip" data-testid="enr-mapping">ID mapping: {mapping.mapped} mapped · {mapping.ambiguous} ambiguous · {mapping.unmapped} unmapped</span>}
            <span className="chip" data-testid="act-significant">{new Set(actRows.filter((r) => r.q < 0.05).map((r) => r.id)).size} with FDR &lt; 0.05</span>
            <a className="btn-ghost" href={api.csvUrl(project, runId, method === "gsva" ? "enrich__scores.parquet" : "enrich__activity.parquet")} download>Download CSV</a>
          </div>
          {figure && <img data-testid="act-figure" className="mx-auto max-h-[640px] rounded-xl bg-white p-2" src={api.figureUrl(project, runId, figure)} alt={figure} />}
          <div className="mt-3 max-h-[420px] overflow-auto">
            <table className="w-full text-sm" data-testid="act-table">
              <thead className="sticky top-0 bg-surface text-left text-muted">
                <tr><th className="py-1">{method === "gsva" ? "Pathway" : method === "progeny" ? "Pathway" : "Regulator"}</th>{method !== "gsva" && <th>Condition</th>}<th>{method === "gsva" ? "F (groups)" : "Activity"}</th><th>P</th><th>FDR</th></tr>
              </thead>
              <tbody>
                {[...actRows].sort((a, b) => a.p - b.p).slice(0, 300).map((r) => (
                  <tr key={`${r.cond}-${r.id}`} className="border-t border-line">
                    <td className="py-1">{r.name}</td>{method !== "gsva" && <td className="text-muted">{r.cond}</td>}<td>{r.score.toFixed(2)}</td>
                    <td>{r.p.toExponential(2)}</td><td>{r.q.toExponential(2)}</td>
                  </tr>
                ))}
              </tbody>
            </table>
          </div>
        </section>
      )}
      {runId && table && graph && (
        <section className="card">
          <div className="mb-2 flex flex-wrap items-center gap-2 text-sm">
            {mapping && <span className="chip" data-testid="enr-mapping">ID mapping: {mapping.mapped} mapped · {mapping.ambiguous} ambiguous · {mapping.unmapped} unmapped</span>}
            <span className="chip" data-testid="net-size">{table.n} nodes · {edges?.n ?? 0} edges</span>
            <a className="btn-ghost" href={api.csvUrl(project, runId, "enrich__nodes.parquet")} download>Nodes CSV</a>
            <a className="btn-ghost" href={api.csvUrl(project, runId, "enrich__edges.parquet")} download>Edges CSV</a>
          </div>
          <div ref={net} data-testid="net-plot" className="w-full" />
        </section>
      )}
      {runId && table && !activity && !graph && (
        <section className="card">
          <div className="mb-2 flex flex-wrap items-center gap-2 text-sm">
            {mapping && <span className="chip" data-testid="enr-mapping">ID mapping: {mapping.mapped} mapped · {mapping.ambiguous} ambiguous · {mapping.unmapped} unmapped</span>}
            <span className="chip" data-testid="enr-significant">{rows.filter((r) => r.q < 0.05).length} sets with FDR &lt; 0.05</span>
            <a className="btn-ghost" href={api.csvUrl(project, runId, method === "gsea" ? "enrich__gsea.parquet" : "enrich__enrichment.parquet")} download>Download CSV</a>
            <a className="btn-ghost" href={api.csvUrl(project, runId, "idmap__id_mapping.parquet")} download>ID mapping CSV</a>
          </div>
          <div ref={plot} data-testid="enr-plot" className="w-full" />
          <div className="mt-3 max-h-[420px] overflow-auto">
            <table className="w-full text-sm" data-testid="enr-table">
              <thead className="sticky top-0 bg-surface text-left text-muted">
                <tr><th className="py-1">Pathway</th><th>Library</th>{rows.some((r) => r.direction) && <th>Dir.</th>}<th>Size</th><th>{method === "gsea" ? "NES" : "Hits"}</th>{method === "topology" && <th>Impact</th>}<th>P</th><th>FDR</th></tr>
              </thead>
              <tbody>
                {[...rows].sort((a, b) => a.p - b.p).slice(0, 300).map((r) => (
                  <tr key={`${r.direction}-${r.id}`} className="border-t border-line" title={r.members}>
                    <td className="py-1">{r.name}</td><td className="text-muted">{r.coll}</td>{rows.some((x) => x.direction) && <td>{r.direction}</td>}
                    <td>{r.size}</td><td>{method === "gsea" ? r.score.toFixed(2) : r.overlap}</td>{method === "topology" && <td>{r.score.toFixed(2)}</td>}<td>{r.p.toExponential(2)}</td><td>{r.q.toExponential(2)}</td>
                  </tr>
                ))}
              </tbody>
            </table>
          </div>
        </section>
      )}
    </div>
  );
}
