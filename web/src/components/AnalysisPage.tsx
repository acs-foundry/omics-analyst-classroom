import Plotly from "plotly.js-dist-min";
import { useEffect, useMemo, useRef, useState } from "react";
import { api, followJob, type ResultTable, type Summary } from "../api";
import { paramDefault, paramMax, useProfile } from "../profile";
import { ErrorBox, Help } from "./ErrorBox";
import { FeatureView } from "./FeatureView";
import { ImageOptions } from "./ImageOptions";
import { plotBase } from "./plotTheme";

// Página de análisis genérica al estilo MetaboAnalyst: fila de parámetros + Submit → paso de receta → gráfico,
// tabla, descargas, Graphics center y Feature view.
export type Field =
  | { key: string; label: string; type: "group"; defaultIndex?: number }
  | { key: string; label: string; type: "select"; options: [string, string][]; default: string }
  | { key: string; label: string; type: "number"; default: number; step?: number; min?: number; max?: number }
  | { key: string; label: string; type: "text"; default: string; placeholder?: string }
  | { key: string; label: string; type: "checkbox"; default: boolean };

export interface AnalysisSpec {
  title: string;
  help: string;
  stepId: string;
  module: string;
  fields: Field[];
  result: string; // nombre de la salida (p. ej. "ttest")
  view: "index" | "bars" | "heatmap" | "static" | "matrix";
  noFeatureView?: boolean; // las filas no son features (p. ej. muestras del dendrograma)
  summary?: string; // salida de una fila con métricas (p. ej. "summary")
  y?: string; // columna del eje y en vistas "index"
  yLabel?: string;
  tableColumns: string[];
  sortBy: string;
  sortDesc?: boolean;
  figure: string; // nombre de la figura para Graphics center
  parent?: string; // paso del que cuelga (p. ej. SHAP cuelga del modelo con CV anidada)
  omitBlock?: boolean; // módulos multi-bloque que reciben `blocks` en lugar de `block`
  toParams?: (values: Record<string, unknown>) => Record<string, unknown>; // campos de texto -> parámetros del módulo
}

interface Manifest {
  steps: { id: string; outputs: Record<string, { file: string }>; figures?: Record<string, string[]>; warnings?: string[] }[];
}

export function AnalysisPage({ spec, project, onDone }: { spec: AnalysisSpec; project: string; onDone: () => void }) {
  const profile = useProfile();
  const [summary, setSummary] = useState<Summary | null>(null);
  const [values, setValues] = useState<Record<string, unknown>>({});
  const [busy, setBusy] = useState(false);
  const [runId, setRunId] = useState<string | null>(null);
  const [table, setTable] = useState<ResultTable | null>(null);
  const [file, setFile] = useState("");
  const [figures, setFigures] = useState<string[]>([]);
  const [warnings, setWarnings] = useState<string[]>([]);
  const [metrics, setMetrics] = useState<ResultTable | null>(null);
  const [feature, setFeature] = useState<string | null>(null);
  const [error, setError] = useState<string | null>(null);
  const plotRef = useRef<HTMLDivElement>(null);
  const groups = useMemo(() => (summary ? Object.keys(summary.groups).filter((g) => g !== "QC" && g !== "BLANK").sort() : []), [summary]);

  useEffect(() => {
    api.summary(project).then((s) => {
      setSummary(s);
      const gs = Object.keys(s.groups).filter((g) => g !== "QC" && g !== "BLANK").sort();
      const init: Record<string, unknown> = {};
      spec.fields.forEach((f) => {
        if (f.type === "group") init[f.key] = gs[f.defaultIndex ?? 0] ?? "";
        else if (f.type === "number") init[f.key] = paramDefault(profile, spec.module, f.key, f.default);
        else init[f.key] = f.default;
      });
      // lo que el usuario haya cambiado mientras cargaba el resumen se respeta
      setValues((v) => ({ ...init, ...v }));
    }).catch((e) => setError(e.message));
  }, [project, spec, profile]);

  const submit = async () => {
    if (!summary) return;
    setBusy(true);
    setError(null);
    try {
      const extraParams = spec.toParams ? spec.toParams(values) : values;
      const params = spec.omitBlock ? extraParams : { block: summary.blocks[0].name, ...extraParams };
      const run = await followJob((await api.upsertStep(project, spec.stepId, spec.module, params, spec.parent)).job);
      const man = (await api.manifest(project, run)) as unknown as Manifest;
      const st = man.steps.find((s) => s.id === spec.stepId)!;
      const f = st.outputs[spec.result].file.replace(/^results\//, "");
      setFile(f);
      setFigures(Object.values(st.figures ?? {}).flat().map((x) => x.replace(/^figures\//, "")));
      setWarnings(([] as string[]).concat(st.warnings ?? []));
      setTable(await api.result(project, run, f));
      setMetrics(spec.summary ? await api.result(project, run, `${spec.stepId}__${spec.summary}.parquet`) : null);
      setRunId(run);
      onDone();
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  const col = (name: string) => table?.columns.indexOf(name) ?? -1;
  const rows = useMemo(() => {
    if (!table) return [];
    const k = table.columns.indexOf(spec.sortBy);
    return [...table.rows].sort((a, b) => {
      const x = Number(a[k]);
      const y = Number(b[k]);
      if (Number.isNaN(x)) return 1;
      if (Number.isNaN(y)) return -1;
      return spec.sortDesc ? Math.abs(y) - Math.abs(x) : x - y;
    });
  }, [table, spec]);

  useEffect(() => {
    const el = plotRef.current;
    if (!el || !table) return;
    const { layout, ink } = plotBase(spec.title);
    const fid = table.rows.map((r) => String(r[col("feature_id")]));
    let traces: unknown[] = [];
    let extra: Record<string, unknown> = {};
    if (spec.view === "index" && spec.y) {
      const sig = col("significant");
      const y = table.rows.map((r) => Number(r[col(spec.y!)]));
      const isSig = table.rows.map((r) => (sig >= 0 ? Boolean(r[sig]) : false));
      traces = [false, true].map((s) => ({
        type: "scattergl", mode: "markers", name: s ? "Significant" : "Non-significant",
        x: y.map((_, i) => i + 1).filter((_, i) => isSig[i] === s), y: y.filter((_, i) => isSig[i] === s),
        customdata: fid.filter((_, i) => isSig[i] === s), hovertemplate: "%{customdata}<br>%{y:.3f}<extra></extra>",
        marker: { color: s ? "#E8318A" : "#9AA3B8", size: 6 },
      }));
      extra = { xaxis: { ...layout.xaxis, title: { text: "Features" } }, yaxis: { ...layout.yaxis, title: { text: spec.yLabel ?? spec.y } } };
    } else if (spec.view === "bars") {
      const top = rows.slice(0, Number(values.top_n ?? 25)).reverse();
      traces = [{
        type: "bar", orientation: "h", x: top.map((r) => Number(r[col("r")])), y: top.map((r) => String(r[col("feature_id")])),
        customdata: top.map((r) => String(r[col("feature_id")])),
        marker: { color: top.map((r) => (Number(r[col("r")]) > 0 ? "#F4A6B7" : "#8EC1E8")) },
      }];
      extra = { xaxis: { ...layout.xaxis, title: { text: "Correlation coefficients" }, range: [-1, 1] }, height: 18 * top.length + 120 };
    } else if (spec.view === "matrix") {
      const ro = col("row_order");
      const co = col("col_order");
      const nr = Math.max(...table.rows.map((r) => Number(r[ro])));
      const nc = Math.max(...table.rows.map((r) => Number(r[co])));
      const rn: string[] = new Array(nr);
      const cn: string[] = new Array(nc);
      const grp: string[] = new Array(nc);
      const z: number[][] = Array.from({ length: nr }, () => new Array(nc).fill(0));
      table.rows.forEach((r) => {
        const i = Number(r[ro]) - 1;
        const j = Number(r[co]) - 1;
        rn[i] = String(r[col("feature_id")]);
        cn[j] = String(r[col("sample_id")]);
        grp[j] = String(r[col("group")]);
        z[i][j] = Number(r[col("value")]);
      });
      const lim = Math.max(...z.flat().map(Math.abs));
      const groupsU = [...new Set(grp)];
      traces = [
        { type: "heatmap", z, x: cn, y: rn, zmin: -lim, zmax: lim, colorscale: [[0, "#2166AC"], [0.5, "#F7F7F7"], [1, "#B2182B"]], customdata: z.map(() => rn), yaxis: "y" },
        { type: "heatmap", z: [grp.map((g) => groupsU.indexOf(g))], x: cn, y: ["group"], showscale: false, colorscale: "Portland", text: [grp], hovertemplate: "%{x}: %{text}<extra></extra>", yaxis: "y2" },
      ];
      extra = { height: Math.max(420, 12 * nr + 160), yaxis: { domain: [0, 0.93], showticklabels: nr <= 80, autorange: "reversed" }, yaxis2: { domain: [0.95, 1] }, xaxis: { showticklabels: nc <= 60 } };
    } else if (spec.view === "heatmap") {
      const oi = col("order_i");
      const n = Math.round(Math.sqrt(table.rows.length));
      const names: string[] = new Array(n);
      const z: number[][] = Array.from({ length: n }, () => new Array(n).fill(0));
      table.rows.forEach((r) => {
        const i = Number(r[oi]) - 1;
        const j = Number(r[col("order_j")]) - 1;
        names[i] = String(r[col("feature_id")]);
        z[j][i] = Number(r[col("r")]);
      });
      traces = [{ type: "heatmap", z, x: names, y: names, zmin: -1, zmax: 1, colorscale: [[0, "#2166AC"], [0.5, "#F7F7F7"], [1, "#B2182B"]] }];
      extra = { height: 640, xaxis: { showticklabels: n <= 60 }, yaxis: { showticklabels: n <= 60, autorange: "reversed" } };
    }
    void Plotly.react(el, traces, { ...layout, ...extra, legend: { orientation: "h", y: 1.1, font: { color: ink } }, height: (extra.height as number) ?? 440 }, { displaylogo: false, responsive: true });
    (el as unknown as { on?: (e: string, f: (ev: { points?: { customdata?: string; x?: string }[] }) => void) => void }).on?.("plotly_click", (ev) => {
      const id = ev.points?.[0]?.customdata;
      if (id && spec.view !== "heatmap" && spec.view !== "matrix" && !spec.noFeatureView) setFeature(id);
    });
  }, [table, rows, spec, values]);

  const set = (k: string, v: unknown) => setValues({ ...values, [k]: v });
  return (
    <div className="grid gap-6">
      <section className="card">
        <h2 className="mb-1 text-lg font-semibold">{spec.title}</h2>
        <Help>{spec.help}</Help>
        <div className="flex flex-wrap items-end gap-3">
          {spec.fields.map((f) => (
            <div key={f.key}>
              {f.type !== "checkbox" && <label className="label" htmlFor={`${spec.stepId}-${f.key}`}>{f.label}</label>}
              {f.type === "group" && (
                <select id={`${spec.stepId}-${f.key}`} data-testid={`f-${f.key}`} className="field" value={String(values[f.key] ?? "")} onChange={(e) => set(f.key, e.target.value)}>
                  {groups.map((g) => <option key={g}>{g}</option>)}
                </select>
              )}
              {f.type === "select" && (
                <select id={`${spec.stepId}-${f.key}`} data-testid={`f-${f.key}`} className="field" value={String(values[f.key] ?? f.default)} onChange={(e) => set(f.key, e.target.value)}>
                  {f.options.map(([v, l]) => <option key={v} value={v}>{l}</option>)}
                </select>
              )}
              {f.type === "number" && (
                <input id={`${spec.stepId}-${f.key}`} data-testid={`f-${f.key}`} type="number" className="field w-28" step={f.step ?? "any"} min={f.min} max={paramMax(profile, spec.module, f.key, f.max)}
                  value={Number(values[f.key] ?? paramDefault(profile, spec.module, f.key, f.default))} onChange={(e) => set(f.key, Number(e.target.value))} />
              )}
              {f.type === "text" && (
                <input id={`${spec.stepId}-${f.key}`} data-testid={`f-${f.key}`} className="field w-56" placeholder={f.placeholder} value={String(values[f.key] ?? "")} onChange={(e) => set(f.key, e.target.value)} />
              )}
              {f.type === "checkbox" && (
                <label className="flex items-center gap-2 pb-2 text-sm">
                  <input type="checkbox" checked={Boolean(values[f.key])} onChange={(e) => set(f.key, e.target.checked)} /> {f.label}
                </label>
              )}
            </div>
          ))}
          <button data-testid="submit-analysis" className="btn-primary" disabled={busy || !summary} onClick={submit}>{busy ? "Running…" : "Submit"}</button>
        </div>
        <ErrorBox error={error} />
        {warnings.map((w, i) => <p key={i} className="mt-2 text-sm text-warn">⚠ {w}</p>)}
      </section>
      {runId && table && (
        <>
          <section className="card">
            {metrics && metrics.rows[0] && (
              <div className="mb-3 flex flex-wrap gap-2 text-sm" data-testid="metrics">
                {metrics.columns.map((c, i) => {
                  const v = metrics.rows[0][i];
                  return <span key={c} className="chip">{c}: <b className="ml-1">{typeof v === "number" ? (Number.isInteger(v) ? v : v.toFixed(3)) : String(v ?? "—")}</b></span>;
                })}
              </div>
            )}
            {spec.view === "static" ? (
              <div className="grid gap-3" data-testid="analysis-static">
                {figures.filter((f) => f.endsWith(".svg")).map((f) => (
                  <img key={f} className="mx-auto max-h-[640px] rounded-xl bg-white p-2" src={api.figureUrl(project, runId, f)} alt={f} />
                ))}
              </div>
            ) : (
              <>
                <div ref={plotRef} data-testid="analysis-plot" />
                {figures.filter((f) => f.endsWith(".svg") && !f.endsWith(`__${spec.figure}.svg`)).map((f) => (
                  <img key={f} className="mx-auto mt-4 max-h-[640px] rounded-xl bg-white p-2" src={api.figureUrl(project, runId, f)} alt={f} />
                ))}
              </>
            )}
            <div className="mt-3 flex flex-wrap gap-2 text-sm">
              {figures.filter((f) => !f.endsWith(".json")).map((f) => (
                <a key={f} className="btn-ghost" href={api.figureUrl(project, runId, f)} download>Download {f.split(".").pop()?.toUpperCase()}</a>
              ))}
              <ImageOptions project={project} runId={runId} step={spec.stepId} figure={spec.figure} />
              <a className="btn-ghost" href={api.csvUrl(project, runId, file)} download>Download CSV</a>
            </div>
          </section>
          {spec.tableColumns.length > 0 && <section className="card">
            <h3 className="mb-2 font-semibold">Results <span className="text-sm font-normal text-muted">(clic en una fila: Feature view)</span></h3>
            <div className="max-h-[480px] overflow-auto">
              <table className="w-full text-sm" data-testid="analysis-table">
                <thead className="sticky top-0 bg-surface text-left text-muted">
                  <tr>{spec.tableColumns.map((c) => <th key={c} className="py-1 pr-3">{c}</th>)}</tr>
                </thead>
                <tbody>
                  {rows.slice(0, 200).map((r, i) => (
                    <tr key={i} className="cursor-pointer border-t border-line hover:bg-elevated" onClick={() => !spec.noFeatureView && setFeature(String(r[col("feature_id")]))}>
                      {spec.tableColumns.map((c) => {
                        const v = r[col(c)];
                        const txt = typeof v === "number" ? (Math.abs(v) < 1e-3 && v !== 0 ? v.toExponential(2) : v.toFixed(4)) : String(v ?? "");
                        return <td key={c} className={`py-1 pr-3 ${c === "feature_id" ? "font-mono" : ""}`}>{txt}</td>;
                      })}
                    </tr>
                  ))}
                </tbody>
              </table>
            </div>
          </section>}
        </>
      )}
      {feature && runId && <FeatureView project={project} runId={runId} feature={feature} onClose={() => setFeature(null)} />}
    </div>
  );
}
