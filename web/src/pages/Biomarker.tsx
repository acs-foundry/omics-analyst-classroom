import Plotly from "plotly.js-dist-min";
import { useEffect, useMemo, useRef, useState } from "react";
import { api, followJob, type ResultTable, type Summary } from "../api";
import { paramDefault, paramMax, useProfile } from "../profile";
import { ErrorBox, Help } from "../components/ErrorBox";
import { FeatureView } from "../components/FeatureView";
import { ImageOptions } from "../components/ImageOptions";
import { GROUP_COLORS, plotBase } from "../components/plotTheme";

// Páginas del módulo Biomarker Analysis (dos grupos): Classical ROC (+ ROC detail), Multivariate Explorer y Tester.

function useGroups(project: string) {
  const [summary, setSummary] = useState<Summary | null>(null);
  const [a, setA] = useState("");
  const [b, setB] = useState("");
  useEffect(() => {
    api.summary(project).then((s) => {
      setSummary(s);
      const gs = Object.keys(s.groups).filter((g) => g !== "QC" && g !== "BLANK").sort();
      setA(gs[0] ?? "");
      setB(gs[1] ?? "");
    }).catch(() => undefined);
  }, [project]);
  const groups = summary ? Object.keys(summary.groups).filter((g) => g !== "QC" && g !== "BLANK").sort() : [];
  return { summary, groups, a, b, setA, setB };
}

function GroupPickers({ groups, a, b, setA, setB }: { groups: string[]; a: string; b: string; setA: (v: string) => void; setB: (v: string) => void }) {
  return (
    <>
      <div>
        <label className="label" htmlFor="bm-a">Group A (controls)</label>
        <select id="bm-a" data-testid="bm-a" className="field" value={a} onChange={(e) => setA(e.target.value)}>
          {groups.map((g) => <option key={g}>{g}</option>)}
        </select>
      </div>
      <div>
        <label className="label" htmlFor="bm-b">Group B (cases)</label>
        <select id="bm-b" data-testid="bm-b" className="field" value={b} onChange={(e) => setB(e.target.value)}>
          {groups.map((g) => <option key={g}>{g}</option>)}
        </select>
      </div>
    </>
  );
}

async function runStep(project: string, id: string, module: string, params: Record<string, unknown>) {
  const run = await followJob((await api.upsertStep(project, id, module, params)).job);
  const man = (await api.manifest(project, run)) as unknown as { steps: { id: string; figures?: Record<string, string[]>; warnings?: string[] }[] };
  const st = man.steps.find((s) => s.id === id)!;
  return {
    run,
    figures: Object.values(st.figures ?? {}).flat().filter((f) => f.endsWith(".svg")).map((f) => f.replace(/^figures\//, "")),
    warnings: ([] as string[]).concat(st.warnings ?? []),
  };
}

function rocTrace(fpr: number[], tpr: number[], name: string, color: string, fill = false) {
  return { type: "scatter", mode: "lines", x: fpr, y: tpr, name, line: { color, shape: "hv" }, fill: fill ? "tozeroy" : undefined, fillcolor: fill ? color + "2E" : undefined };
}

function rocLayout(title: string) {
  const { layout } = plotBase(title);
  return {
    ...layout,
    height: 440,
    xaxis: { ...layout.xaxis, title: { text: "False positive rate (1 - specificity)" }, range: [0, 1] },
    yaxis: { ...layout.yaxis, title: { text: "True positive rate (sensitivity)" }, range: [0, 1.02], scaleanchor: "x" },
    shapes: [{ type: "line", x0: 0, y0: 0, x1: 1, y1: 1, line: { dash: "dot", color: "#9AA3B8" } }],
    legend: { orientation: "h", y: -0.25 },
  };
}

const fmt = (v: unknown, d = 3) => (typeof v === "number" ? (Math.abs(v) < 1e-3 && v !== 0 ? v.toExponential(2) : v.toFixed(d)) : String(v ?? ""));

// ------------------------------------------------------------------ Classical ROC
export function ClassicalRocPage({ project, onDone }: { project: string; onDone: () => void }) {
  const g = useGroups(project);
  const [ci, setCi] = useState("delong");
  const [busy, setBusy] = useState(false);
  const [res, setRes] = useState<{ run: string; roc: ResultTable; curves: ResultTable; figures: string[]; warnings: string[] } | null>(null);
  const [detail, setDetail] = useState<string | null>(null);
  const [feature, setFeature] = useState<string | null>(null);
  const [error, setError] = useState<string | null>(null);
  const ref = useRef<HTMLDivElement>(null);
  const submit = async () => {
    if (!g.summary) return;
    setBusy(true);
    setError(null);
    try {
      const r = await runStep(project, "classicalroc", "roc_univariate", { block: g.summary.blocks[0].name, group_a: g.a, group_b: g.b, ci_method: ci });
      const [roc, curves] = await Promise.all([api.result(project, r.run, "classicalroc__roc.parquet"), api.result(project, r.run, "classicalroc__curves.parquet")]);
      setRes({ ...r, roc, curves });
      const ai = roc.columns.indexOf("auc");
      const best = [...roc.rows].sort((x, y) => Number(y[ai]) - Number(x[ai]))[0];
      setDetail(String(best?.[0] ?? ""));
      onDone();
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };
  const rows = useMemo(() => {
    if (!res) return [];
    const ai = res.roc.columns.indexOf("auc");
    return [...res.roc.rows].sort((x, y) => Number(y[ai]) - Number(x[ai]));
  }, [res]);
  const c = (n: string) => res?.roc.columns.indexOf(n) ?? -1;
  const drow = rows.find((r) => String(r[0]) === detail);
  useEffect(() => {
    const el = ref.current;
    if (!el || !res || !detail) return;
    const ci2 = (n: string) => res.curves.columns.indexOf(n);
    const pts = res.curves.rows.filter((r) => String(r[ci2("feature_id")]) === detail).sort((x, y) => Number(x[ci2("fpr")]) - Number(y[ci2("fpr")]) || Number(x[ci2("tpr")]) - Number(y[ci2("tpr")]));
    const r = rows.find((x) => String(x[0]) === detail)!;
    const sens = Number(r[c("sensitivity")]);
    const spec = Number(r[c("specificity")]);
    void Plotly.react(el, [
      rocTrace(pts.map((p) => Number(p[ci2("fpr")])), pts.map((p) => Number(p[ci2("tpr")])), `AUC ${fmt(r[c("auc")])} (${fmt(r[c("ci_lo")])}–${fmt(r[c("ci_hi")])})`, "#2B4FB0", true),
      { type: "scatter", mode: "markers", x: [1 - spec], y: [sens], name: `Youden cutoff ${fmt(r[c("cutoff_original")], 4)}`, marker: { color: "#D03A3A", size: 10 } },
    ], rocLayout(detail), { displaylogo: false, responsive: true });
  }, [res, detail, rows]);
  return (
    <div className="grid gap-6">
      <section className="card">
        <h2 className="mb-1 text-lg font-semibold">Classical univariate ROC curve analysis</h2>
        <Help>Para cada feature: AUC con su IC al 95 %, punto de corte óptimo (índice de Youden) con sensibilidad y especificidad, t-test y fold change. El corte se da también en la escala original (sin log). Clic en una fila: ROC detail.</Help>
        <div className="flex flex-wrap items-end gap-3">
          <GroupPickers {...g} />
          <div>
            <label className="label" htmlFor="bm-ci">Confidence interval</label>
            <select id="bm-ci" className="field" value={ci} onChange={(e) => setCi(e.target.value)}>
              <option value="delong">DeLong</option>
              <option value="bootstrap">Bootstrap (500)</option>
            </select>
          </div>
          <button data-testid="submit-roc" className="btn-primary" disabled={busy || !g.a || !g.b || g.a === g.b} onClick={submit}>{busy ? "Running…" : "Submit"}</button>
        </div>
        <ErrorBox error={error} />
        {res?.warnings.map((w, i) => <p key={i} className="mt-2 text-sm text-warn">⚠ {w}</p>)}
      </section>
      {res && (
        <>
          <section className="card">
            <h3 className="mb-2 font-semibold">ROC detail · <span className="font-mono">{detail}</span></h3>
            <div className="grid gap-4 lg:grid-cols-[1.3fr_1fr]">
              <div ref={ref} data-testid="roc-detail" />
              {drow && (
                <div className="text-sm">
                  <table className="w-full">
                    <tbody>
                      {[["AUC", fmt(drow[c("auc")])], ["95 % CI", `${fmt(drow[c("ci_lo")])} – ${fmt(drow[c("ci_hi")])}`], ["Optimal cutoff (original scale)", fmt(drow[c("cutoff_original")], 4)],
                        ["Cutoff (analysed scale)", fmt(drow[c("cutoff")], 4)], ["Direction", String(drow[c("direction")])], ["Sensitivity", fmt(drow[c("sensitivity")])],
                        ["Specificity", fmt(drow[c("specificity")])], ["t-test p", fmt(drow[c("p.value")])], ["log2(FC)", fmt(drow[c("log2fc")])]].map(([k, v]) => (
                        <tr key={k} className="border-t border-line"><td className="py-1 text-muted">{k}</td><td className="font-medium">{v}</td></tr>
                      ))}
                    </tbody>
                  </table>
                  <button className="btn-ghost mt-3" onClick={() => setFeature(detail)}>Box plot (Feature view)</button>
                </div>
              )}
            </div>
            <div className="mt-3 flex flex-wrap gap-2 text-sm">
              {res.figures.map((f) => <a key={f} className="btn-ghost" href={api.figureUrl(project, res.run, f)} download>Top features · SVG</a>)}
              <ImageOptions project={project} runId={res.run} step="classicalroc" figure="roc_top" />
              <a className="btn-ghost" href={api.csvUrl(project, res.run, "classicalroc__roc.parquet")} download>Download CSV</a>
            </div>
          </section>
          <section className="card">
            <div className="max-h-[480px] overflow-auto">
              <table className="w-full text-sm" data-testid="roc-table">
                <thead className="sticky top-0 bg-surface text-left text-muted">
                  <tr>{["Feature", "AUC", "CI", "p (t-test)", "log2FC", "Cutoff", "Sens.", "Spec."].map((h) => <th key={h} className="py-1 pr-3">{h}</th>)}</tr>
                </thead>
                <tbody>
                  {rows.slice(0, 300).map((r) => (
                    <tr key={String(r[0])} className={`cursor-pointer border-t border-line hover:bg-elevated ${String(r[0]) === detail ? "bg-elevated" : ""}`} onClick={() => setDetail(String(r[0]))}>
                      <td className="py-1 pr-3 font-mono">{String(r[0])}</td>
                      <td className="pr-3 font-medium">{fmt(r[c("auc")])}</td>
                      <td className="pr-3">{fmt(r[c("ci_lo")])}–{fmt(r[c("ci_hi")])}</td>
                      <td className="pr-3">{fmt(r[c("p.value")])}</td>
                      <td className="pr-3">{fmt(r[c("log2fc")])}</td>
                      <td className="pr-3">{fmt(r[c("cutoff_original")], 4)}</td>
                      <td className="pr-3">{fmt(r[c("sensitivity")])}</td>
                      <td className="pr-3">{fmt(r[c("specificity")])}</td>
                    </tr>
                  ))}
                </tbody>
              </table>
            </div>
          </section>
        </>
      )}
      {feature && res && <FeatureView project={project} runId={res.run} feature={feature} onClose={() => setFeature(null)} />}
    </div>
  );
}

// ------------------------------------------------------------------ Multivariate Explorer
const CLASSIFIERS: [string, string][] = [["rf", "Random Forest"], ["svm", "Linear SVM"], ["plsda", "PLS-DA"], ["logistic", "Logistic regression"]];

export function MultiRocPage({ project, onDone }: { project: string; onDone: () => void }) {
  const profile = useProfile();
  const g = useGroups(project);
  const [classifier, setClassifier] = useState("rf");
  const [runs, setRuns] = useState(() => paramDefault(profile, "roc_multivariate", "runs", 50));
  const [busy, setBusy] = useState(false);
  const [res, setRes] = useState<{ run: string; models: ResultTable; curves: ResultTable; selection: ResultTable; figures: string[]; warnings: string[] } | null>(null);
  const [error, setError] = useState<string | null>(null);
  const ref = useRef<HTMLDivElement>(null);
  const submit = async () => {
    if (!g.summary) return;
    setBusy(true);
    setError(null);
    try {
      const r = await runStep(project, "multiroc", "roc_multivariate", { block: g.summary.blocks[0].name, group_a: g.a, group_b: g.b, classifier, runs });
      const [models, curves, selection] = await Promise.all(["models", "curves", "selection"].map((n) => api.result(project, r.run, `multiroc__${n}.parquet`)));
      setRes({ ...r, models, curves, selection });
      onDone();
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };
  useEffect(() => {
    const el = ref.current;
    if (!el || !res) return;
    const mc = (n: string) => res.models.columns.indexOf(n);
    const cc = (n: string) => res.curves.columns.indexOf(n);
    const traces = res.models.rows.map((m, i) => {
      const pts = res.curves.rows.filter((r) => r[cc("model")] === m[mc("model")]);
      return rocTrace(pts.map((p) => Number(p[cc("fpr")])), pts.map((p) => Number(p[cc("tpr")])), `${m[mc("n_features")]} features · AUC ${fmt(m[mc("auc")])}`, GROUP_COLORS[i % GROUP_COLORS.length]);
    });
    void Plotly.react(el, traces, rocLayout("Multivariate ROC curves (Monte-Carlo CV)"), { displaylogo: false, responsive: true });
  }, [res]);
  return (
    <div className="grid gap-6">
      <section className="card">
        <h2 className="mb-1 text-lg font-semibold">Multivariate ROC curve explorer</h2>
        <Help>Construye modelos con 2, 3, 5, 10, 20 y 50 features por validación cruzada de Monte Carlo (2/3 entrenamiento, 1/3 prueba). En cada partición las features se eligen solo con las muestras de entrenamiento, así que el AUC no está inflado.</Help>
        <div className="flex flex-wrap items-end gap-3">
          <GroupPickers {...g} />
          <div>
            <label className="label" htmlFor="mr-cl">Classification method</label>
            <select id="mr-cl" data-testid="mr-classifier" className="field" value={classifier} onChange={(e) => setClassifier(e.target.value)}>
              {CLASSIFIERS.map(([v, l]) => <option key={v} value={v}>{l}</option>)}
            </select>
          </div>
          <div>
            <label className="label" htmlFor="mr-runs">MCCV runs</label>
            <input id="mr-runs" data-testid="mr-runs" type="number" className="field w-24" min={5} max={paramMax(profile, "roc_multivariate", "runs", 500)} value={runs} onChange={(e) => setRuns(Number(e.target.value))} />
          </div>
          <button data-testid="submit-multiroc" className="btn-primary" disabled={busy || !g.a || !g.b || g.a === g.b} onClick={submit}>{busy ? "Running…" : "Submit"}</button>
        </div>
        <ErrorBox error={error} />
        {res?.warnings.map((w, i) => <p key={i} className="mt-2 text-sm text-warn">⚠ {w}</p>)}
      </section>
      {res && (
        <section className="card">
          <div className="grid gap-4 lg:grid-cols-[1.4fr_1fr]">
            <div ref={ref} data-testid="multiroc-plot" />
            <div className="text-sm">
              <table className="w-full" data-testid="multiroc-models">
                <thead className="text-left text-muted"><tr><th className="py-1">Model</th><th>Features</th><th>AUC</th><th>95 % CI</th></tr></thead>
                <tbody>
                  {res.models.rows.map((m) => (
                    <tr key={String(m[0])} className="border-t border-line"><td className="py-1">{String(m[0])}</td><td>{String(m[1])}</td><td className="font-medium">{fmt(m[2])}</td><td>{fmt(m[3])}–{fmt(m[4])}</td></tr>
                  ))}
                </tbody>
              </table>
              <h4 className="mb-1 mt-4 font-semibold">Most selected features</h4>
              <table className="w-full">
                <tbody>
                  {res.selection.rows.slice(0, 15).map((s) => (
                    <tr key={String(s[0])} className="border-t border-line"><td className="py-1 font-mono">{String(s[0])}</td><td>{fmt(s[1], 2)}</td></tr>
                  ))}
                </tbody>
              </table>
            </div>
          </div>
          <div className="mt-3 flex flex-wrap gap-2 text-sm">
            <ImageOptions project={project} runId={res.run} step="multiroc" figure="roc_multi" />
            <a className="btn-ghost" href={api.csvUrl(project, res.run, "multiroc__models.parquet")} download>Models · CSV</a>
            <a className="btn-ghost" href={api.csvUrl(project, res.run, "multiroc__selection.parquet")} download>Feature selection · CSV</a>
          </div>
        </section>
      )}
    </div>
  );
}

// ------------------------------------------------------------------ Tester
export function TesterPage({ project, onDone }: { project: string; onDone: () => void }) {
  const g = useGroups(project);
  const [classifier, setClassifier] = useState("logistic");
  const [features, setFeatures] = useState("");
  const [busy, setBusy] = useState(false);
  const [res, setRes] = useState<{ run: string; perf: ResultTable; curve: ResultTable; pred: ResultTable; warnings: string[] } | null>(null);
  const [error, setError] = useState<string | null>(null);
  const ref = useRef<HTMLDivElement>(null);
  const submit = async () => {
    if (!g.summary) return;
    const feats = features.split(/[,\s]+/).map((f) => f.trim()).filter(Boolean);
    setBusy(true);
    setError(null);
    try {
      const r = await runStep(project, "tester", "roc_tester", { block: g.summary.blocks[0].name, group_a: g.a, group_b: g.b, classifier, features: feats });
      const [perf, curve, pred] = await Promise.all(["performance", "curve", "predictions"].map((n) => api.result(project, r.run, `tester__${n}.parquet`)));
      setRes({ run: r.run, perf, curve, pred, warnings: r.warnings });
      onDone();
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };
  useEffect(() => {
    const el = ref.current;
    if (!el || !res) return;
    const p = res.perf.rows[0];
    const pc = (n: string) => res.perf.columns.indexOf(n);
    void Plotly.react(el, [rocTrace(res.curve.rows.map((r) => Number(r[0])), res.curve.rows.map((r) => Number(r[1])), `AUC ${fmt(p[pc("auc")])} (${fmt(p[pc("ci_lo")])}–${fmt(p[pc("ci_hi")])})`, "#2B4FB0", true)],
      rocLayout("Model performance (Monte-Carlo CV)"), { displaylogo: false, responsive: true });
  }, [res]);
  return (
    <div className="grid gap-6">
      <section className="card">
        <h2 className="mb-1 text-lg font-semibold">ROC Tester</h2>
        <Help>
          Construye un modelo con las features que elijas (p. ej. las mejores de Classical ROC) y evalúalo por validación cruzada. Las muestras
          subidas sin clase {g.summary?.unlabeled ? <b>({g.summary.unlabeled} en este proyecto)</b> : null} se predicen con el modelo.
        </Help>
        <div className="flex flex-wrap items-end gap-3">
          <GroupPickers {...g} />
          <div>
            <label className="label" htmlFor="ts-cl">Classification method</label>
            <select id="ts-cl" className="field" value={classifier} onChange={(e) => setClassifier(e.target.value)}>
              {CLASSIFIERS.map(([v, l]) => <option key={v} value={v}>{l}</option>)}
            </select>
          </div>
          <div className="min-w-72 flex-1">
            <label className="label" htmlFor="ts-f">Features (separated by commas)</label>
            <input id="ts-f" data-testid="ts-features" className="field" placeholder="met0001, met0002, met0003" value={features} onChange={(e) => setFeatures(e.target.value)} />
            <button data-testid="ts-top10" type="button" className="mt-1 text-xs text-accent underline" onClick={async () => {
              try {
                setFeatures(await topFromDifferential(project, 10));
              } catch (e) {
                setError((e as Error).message);
              }
            }}>Use the 10 features with the lowest FDR in the last differential analysis</button>
          </div>
          <button data-testid="submit-tester" className="btn-primary" disabled={busy || !features.trim() || g.a === g.b} onClick={submit}>{busy ? "Running…" : "Submit"}</button>
        </div>
        <ErrorBox error={error} />
        {res?.warnings.map((w, i) => <p key={i} className="mt-2 text-sm text-warn">⚠ {w}</p>)}
      </section>
      {res && (
        <section className="card">
          <div className="grid gap-4 lg:grid-cols-[1.3fr_1fr]">
            <div ref={ref} data-testid="tester-plot" />
            <div className="text-sm">
              <h4 className="mb-1 font-semibold">Predicted class of new samples</h4>
              {res.pred.rows.length === 0 ? (
                <p className="text-muted">No hay muestras sin etiqueta.</p>
              ) : (
                <table className="w-full" data-testid="tester-predictions">
                  <thead className="text-left text-muted"><tr><th className="py-1">Sample</th><th>P({g.b})</th><th>Predicted</th></tr></thead>
                  <tbody>
                    {res.pred.rows.map((r) => (
                      <tr key={String(r[0])} className="border-t border-line"><td className="py-1 font-mono">{String(r[0])}</td><td>{fmt(r[1])}</td><td className="font-medium">{String(r[2])}</td></tr>
                    ))}
                  </tbody>
                </table>
              )}
            </div>
          </div>
          <div className="mt-3 flex flex-wrap gap-2 text-sm">
            <ImageOptions project={project} runId={res.run} step="tester" figure="roc_tester" />
            <a className="btn-ghost" href={api.csvUrl(project, res.run, "tester__predictions.parquet")} download>Predictions · CSV</a>
          </div>
        </section>
      )}
    </div>
  );
}

// Las n features con menor FDR del último diferencial de la receta (de_limma, modelo, conteos, dream o t-test).
async function topFromDifferential(project: string, n: number): Promise<string> {
  const rec = await api.recipe(project);
  const de = [...rec.steps].reverse().find((st) => ["de_limma", "de_design", "de_counts", "de_dream", "ttest"].includes(st.module));
  if (!de) throw new Error("No hay ningún análisis diferencial en la receta (Volcano, T-test o modelo lineal).");
  const runs = await api.runs(project);
  const file = `${de.id}__${de.module === "ttest" ? "ttest" : "de"}.parquet`;
  for (const r of runs.slice(0, 20)) {
    try {
      const t = await api.result(project, r.run_id, file, 1_000_000);
      const qi = t.columns.indexOf(de.module === "ttest" ? "fdr" : "adj.P.Val");
      const fi = t.columns.indexOf("feature_id");
      const ci = t.columns.indexOf("contrast");
      const first = ci >= 0 ? String(t.rows[0]?.[ci]) : null;
      return t.rows.filter((x) => first === null || String(x[ci]) === first).filter((x) => x[qi] != null)
        .sort((x, y) => Number(x[qi]) - Number(y[qi])).slice(0, n).map((x) => String(x[fi])).join(", ");
    } catch {
      // este run no tiene ese paso: se prueba el anterior
    }
  }
  throw new Error("No encuentro los resultados del diferencial: vuelve a ejecutarlo.");
}
