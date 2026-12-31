import { useEffect, useMemo, useState } from "react";
import { api, type Recipe, type Step } from "../api";
import { ErrorBox, Help } from "../components/ErrorBox";

// T39: la receta como DAG. Capas por dependencia (input o parent), color por tipo de paso, estado del último run.
const PROCESSING = new Set(["edit_exclude", "filter_features", "filter_prevalence", "filter_expr", "filter_min_peptides",
  "filter_missing_by_group", "missing_values", "normalize", "norm_counts", "norm_microbiome", "norm_median_center",
  "transform_log2", "tax_glom"]);
const INTERP = new Set(["id_mapping", "enrich_ora", "enrich_gsea", "enrich_msea", "gsva", "tf_activity", "subnetwork",
  "pathway_topology"]);
const kind = (m: string) => (PROCESSING.has(m) ? "processing" : INTERP.has(m) ? "interpretation" : m.startsWith("ml_") ? "ml"
  : m.startsWith("de_") || m.startsWith("da_") || ["ttest", "anova", "fold_change"].includes(m) ? "differential" : "analysis");
const COLORS: Record<string, string> = { processing: "#4E79A7", differential: "#E15759", interpretation: "#59A14F",
  ml: "#B07AA1", analysis: "#9C755F" };
interface StepStatus { cached: boolean; warnings: number; duration_s?: number }

export function RecipePage({ project }: { project: string }) {
  const [recipe, setRecipe] = useState<Recipe | null>(null);
  const [status, setStatus] = useState<Record<string, StepStatus>>({});
  const [sel, setSel] = useState<string | null>(null);
  const [error, setError] = useState<string | null>(null);
  const load = async () => {
    try {
      const r = await api.recipe(project);
      setRecipe(r);
      const runs = await api.runs(project);
      if (runs.length) {
        const man = (await api.manifest(project, runs[0].run_id)) as unknown as { steps: { id: string; cached: boolean; warnings?: string[]; duration_s?: number }[] };
        setStatus(Object.fromEntries(man.steps.map((s) => [s.id, { cached: s.cached, warnings: ([] as string[]).concat(s.warnings ?? []).length, duration_s: s.duration_s }])));
      }
    } catch (e) {
      setError((e as Error).message);
    }
  };
  useEffect(() => {
    void load();
  }, [project]); // eslint-disable-line react-hooks/exhaustive-deps

  const layout = useMemo(() => {
    const steps: Step[] = recipe?.steps ?? [];
    const depth: Record<string, number> = {};
    const parentOf = (s: Step) => s.input && s.input !== "dataset" ? s.input : null;
    for (const s of steps) {
      const p = parentOf(s);
      depth[s.id] = p && p in depth ? depth[p] + 1 : 0;
    }
    const cols: Record<number, Step[]> = {};
    steps.forEach((s) => (cols[depth[s.id]] ??= []).push(s));
    const W = 170, H = 54, GX = 60, GY = 22;
    const pos: Record<string, { x: number; y: number }> = {};
    Object.entries(cols).forEach(([d, ss]) => ss.forEach((s, i) => (pos[s.id] = { x: 20 + Number(d) * (W + GX), y: 20 + i * (H + GY) })));
    const maxD = Math.max(0, ...Object.values(depth));
    const maxN = Math.max(1, ...Object.values(cols).map((c) => c.length));
    const edges = steps.filter((s) => parentOf(s) && pos[parentOf(s)!]).map((s) => ({ from: parentOf(s)!, to: s.id }));
    return { steps, pos, edges, W, H, width: 40 + (maxD + 1) * (W + GX), height: 40 + maxN * (H + GY) };
  }, [recipe]);

  const step = layout.steps.find((s) => s.id === sel);
  const remove = async () => {
    if (!step || !window.confirm(`¿Quitar el paso «${step.id}» de la receta? Los pasos que cuelgan de él se recolocan.`)) return;
    try {
      await api.deleteStep(project, step.id);
      setSel(null);
      await load();
    } catch (e) {
      setError((e as Error).message);
    }
  };
  return (
    <div className="grid gap-6">
      <section className="card">
        <h2 className="mb-1 text-lg font-semibold">Recipe</h2>
        <Help>La receta que se ha construido con cada Submit, como un grafo: cada caja es un paso y cada flecha, de qué paso toma los datos. Pulsa una caja para ver sus parámetros. El color indica el tipo: procesado, diferencial, interpretación, ML u otros análisis.</Help>
        <div className="mb-3 flex flex-wrap gap-3 text-xs">
          {Object.entries(COLORS).map(([k, c]) => <span key={k} className="flex items-center gap-1"><span className="inline-block h-3 w-3 rounded" style={{ background: c }} />{k}</span>)}
        </div>
        <div className="overflow-auto rounded-xl border border-line bg-elevated/40">
          <svg data-testid="recipe-canvas" width={layout.width} height={layout.height}>
            <defs><marker id="arr" viewBox="0 0 10 10" refX="10" refY="5" markerWidth="6" markerHeight="6" orient="auto"><path d="M0,0 L10,5 L0,10 z" fill="#8A94A6" /></marker></defs>
            {layout.edges.map((e) => {
              const a = layout.pos[e.from];
              const b = layout.pos[e.to];
              const x1 = a.x + layout.W, y1 = a.y + layout.H / 2, x2 = b.x, y2 = b.y + layout.H / 2;
              return <path key={`${e.from}-${e.to}`} data-testid={`edge-${e.from}-${e.to}`} d={`M${x1},${y1} C${x1 + 30},${y1} ${x2 - 30},${y2} ${x2},${y2}`} fill="none" stroke="#8A94A6" strokeWidth={1.5} markerEnd="url(#arr)" />;
            })}
            {layout.steps.map((s) => {
              const p = layout.pos[s.id];
              const st = status[s.id];
              return (
                <g key={s.id} data-testid={`node-${s.id}`} transform={`translate(${p.x},${p.y})`} className="cursor-pointer" onClick={() => setSel(s.id)}>
                  <rect width={layout.W} height={layout.H} rx={10} fill="var(--surface, #fff)" stroke={COLORS[kind(s.module)]} strokeWidth={sel === s.id ? 3 : 1.5} />
                  <rect width={6} height={layout.H} rx={3} fill={COLORS[kind(s.module)]} />
                  <text x={14} y={21} fontSize={12} fontWeight={600} fill="currentColor">{s.id}</text>
                  <text x={14} y={38} fontSize={10.5} fill="#8A94A6">{s.module}</text>
                  {st && <text x={layout.W - 8} y={21} fontSize={10} textAnchor="end" fill={st.warnings ? "#D97706" : "#8A94A6"}>{st.cached ? "cached" : `${st.duration_s ?? ""}s`}{st.warnings ? ` ⚠${st.warnings}` : ""}</text>}
                </g>
              );
            })}
          </svg>
        </div>
        {!layout.steps.length && <p className="mt-2 text-sm text-muted">La receta está vacía: haz un Submit en cualquier página.</p>}
        <ErrorBox error={error} />
      </section>
      {step && (
        <section className="card" data-testid="recipe-step">
          <div className="mb-2 flex items-center gap-3">
            <h3 className="font-semibold">{step.id}</h3><span className="chip">{step.module}</span>
            {step.input && <span className="text-sm text-muted">input: {step.input}</span>}
            <button className="btn-ghost ml-auto text-sm" data-testid="recipe-delete" onClick={remove}>Remove step</button>
          </div>
          <pre className="max-h-72 overflow-auto rounded-xl bg-elevated p-3 text-xs">{JSON.stringify(step.params, null, 2)}</pre>
        </section>
      )}
    </div>
  );
}
