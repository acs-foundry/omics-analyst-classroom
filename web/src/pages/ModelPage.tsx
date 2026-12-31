import { useEffect, useMemo, useState } from "react";
import { api, followJob, type ResultTable, type Summary } from "../api";
import { ErrorBox, Help } from "../components/ErrorBox";
import { FeatureView } from "../components/FeatureView";
import { ImageOptions } from "../components/ImageOptions";
import { Volcano, type VolcanoPoint } from "../components/Volcano";

// Statistical Analysis [metadata table]: modelo lineal con factor de interés, covariables y bloque (emparejamiento o
// medidas repetidas), como el «Linear models with covariate adjustment» de MetaboAnalyst.
// Con counts = true es la expresión diferencial de conteos (T22): limma-voom, DESeq2 o edgeR QL con la misma fórmula.
export function ModelPage({ project, onDone, counts = false }: { project: string; onDone: () => void; counts?: boolean }) {
  const stepId = counts ? "countde" : "model";
  const [method, setMethod] = useState("voom");
  const [randomBlock, setRandomBlock] = useState(false);
  const [plotKind, setPlotKind] = useState<"volcano" | "ma">("volcano");
  const [summary, setSummary] = useState<Summary | null>(null);
  const [factor, setFactor] = useState("group");
  const [covariates, setCovariates] = useState<Set<string>>(new Set());
  const [blockBy, setBlockBy] = useState("");
  const [contrasts, setContrasts] = useState("");
  const [busy, setBusy] = useState(false);
  const [runId, setRunId] = useState<string | null>(null);
  const [table, setTable] = useState<ResultTable | null>(null);
  const [model, setModel] = useState<ResultTable | null>(null);
  const [contrast, setContrast] = useState("");
  const [warnings, setWarnings] = useState<string[]>([]);
  const [feature, setFeature] = useState<string | null>(null);
  const [error, setError] = useState<string | null>(null);

  useEffect(() => {
    api.summary(project).then((s) => {
      setSummary(s);
      const lv = (s.design_columns?.group ?? []).filter((g) => g !== "QC" && g !== "BLANK");
      // valores por defecto solo si el usuario no ha escrito ya algo (el resumen puede llegar después)
      if (lv.length >= 2) setContrasts((c) => c || `${lv[1]}_vs_${lv[0]} = ${lv[1]} - ${lv[0]}`);
      if (s.design_columns?.pairing) setBlockBy((b) => b || "pairing");
    }).catch((e) => setError(e.message));
  }, [project]);

  const variables = useMemo(() => [...Object.keys(summary?.design_columns ?? {}), ...(summary?.clinical ?? [])], [summary]);
  const levels = (summary?.design_columns?.[factor] ?? []).filter((g) => g !== "QC" && g !== "BLANK");

  const submit = async () => {
    if (!summary) return;
    setBusy(true);
    setError(null);
    try {
      const blk = (counts && summary.blocks.find((b) => b.layer === "transcriptomica")) || summary.blocks[0];
      // dream: el bloque como efecto aleatorio (medidas repetidas), con conteos o con datos en escala log
      const dream = counts ? method === "dream" : randomBlock && !!blockBy;
      if (dream && !blockBy) throw new Error("dream necesita un factor de bloqueo (sujeto o animal).");
      const params = {
        ...(counts && !dream ? { method } : {}),
        block: blk.name, factor, covariates: [...covariates], block_by: blockBy,
        contrasts: contrasts.split("\n").map((l) => l.trim()).filter(Boolean),
      };
      const modId = dream ? "de_dream" : counts ? "de_counts" : "de_design";
      const run = await followJob((await api.upsertStep(project, stepId, modId, params)).job);
      const man = (await api.manifest(project, run)) as unknown as { steps: { id: string; warnings?: string[] }[] };
      setWarnings(([] as string[]).concat(man.steps.find((s) => s.id === stepId)?.warnings ?? []));
      const [t, m] = await Promise.all([api.result(project, run, `${stepId}__de.parquet`), api.result(project, run, `${stepId}__model.parquet`)]);
      setTable(t);
      setModel(m);
      setContrast(String(t.rows[0]?.[t.columns.indexOf("contrast")] ?? ""));
      setRunId(run);
      onDone();
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  const points: VolcanoPoint[] = useMemo(() => {
    if (!table) return [];
    const i = (c: string) => table.columns.indexOf(c);
    return table.rows.filter((r) => String(r[i("contrast")]) === contrast)
      .filter((r) => r[i("P.Value")] != null && r[i("logFC")] != null)
      // DESeq2 deja sin FDR los genes del filtrado independiente: cuentan como no significativos
      .map((r) => ({ id: String(r[i("feature_id")]), logFC: Number(r[i("logFC")]), p: Number(r[i("P.Value")]),
        q: r[i("adj.P.Val")] == null ? 1 : Number(r[i("adj.P.Val")]), ave: Number(r[i("AveExpr")]) }));
  }, [table, contrast]);
  const contrastNames = table ? [...new Set(table.rows.map((r) => String(r[table.columns.indexOf("contrast")])))] : [];
  const sig = points.filter((d) => d.q < 0.05).sort((a, b) => a.p - b.p);
  const corr = model?.rows[0]?.[model.columns.indexOf("block_correlation")];
  const hasCI = !!table?.columns.includes("CI.L");
  const fitted = model?.columns.includes("method") ? String(model.rows[0]?.[model.columns.indexOf("method")] ?? "") : "";

  return (
    <div className="grid gap-6">
      <section className="card">
        <h2 className="mb-1 text-lg font-semibold">{counts ? "Differential expression (counts)" : "Linear models with covariate adjustment"}</h2>
        <Help>
          Elige el factor de interés, las covariables que deben ajustarse (entran en la fórmula del modelo, no se «restan» antes)
          y, si hay muestras emparejadas o medidas repetidas, el factor de bloqueo (correlación intra-sujeto con duplicateCorrelation).
        </Help>
        {counts && (
          <div className="mb-4 flex flex-wrap gap-4 text-sm" role="radiogroup" aria-label="Method">
            {[["voom", "limma-voom"], ["deseq2", "DESeq2 (Wald)"], ["edger", "edgeR (quasi-likelihood F)"], ["dream", "dream (random effect)"]].map(([v, l]) => (
              <label key={v} className="flex items-center gap-2">
                <input type="radio" name="de-method" data-testid={`de-${v}`} checked={method === v} onChange={() => setMethod(v)} /> {l}
              </label>
            ))}
            <span className="text-xs text-muted">voom trata el bloque como correlación intra-bloque; DESeq2 y edgeR, como efecto fijo; dream, como efecto aleatorio (medidas repetidas). Siempre sobre los conteos crudos.</span>
          </div>
        )}
        <div className="grid gap-4 lg:grid-cols-3">
          <div>
            <label className="label" htmlFor="md-f">Primary factor</label>
            <select id="md-f" data-testid="md-factor" className="field" value={factor} onChange={(e) => setFactor(e.target.value)}>
              {Object.keys(summary?.design_columns ?? {}).map((c) => <option key={c}>{c}</option>)}
            </select>
            <p className="mt-1 text-xs text-muted">Niveles: {levels.join(", ") || "—"}</p>
          </div>
          <div>
            <div className="label">Covariates</div>
            <div className="max-h-32 overflow-y-auto rounded-xl border border-line p-2 text-sm">
              {variables.filter((v) => v !== factor && v !== blockBy).map((v) => (
                <label key={v} className="flex items-center gap-2">
                  <input type="checkbox" data-testid={`md-cov-${v}`} checked={covariates.has(v)} onChange={() => {
                    const n = new Set(covariates);
                    if (n.has(v)) n.delete(v);
                    else n.add(v);
                    setCovariates(n);
                  }} /> {v}
                </label>
              ))}
              {variables.length <= 1 && <span className="text-muted">No hay otras variables.</span>}
            </div>
          </div>
          <div>
            <label className="label" htmlFor="md-b">Blocking factor (paired / repeated measures)</label>
            <select id="md-b" data-testid="md-block" className="field" value={blockBy} onChange={(e) => setBlockBy(e.target.value)}>
              <option value="">None</option>
              {Object.keys(summary?.design_columns ?? {}).filter((c) => c !== factor).map((c) => <option key={c}>{c}</option>)}
            </select>
            {!counts && blockBy && (
              <label className="mt-2 flex items-center gap-2 text-sm">
                <input type="checkbox" data-testid="md-random" checked={randomBlock} onChange={(e) => setRandomBlock(e.target.checked)} />
                Random effect (dream) instead of duplicateCorrelation
              </label>
            )}
          </div>
        </div>
        <div className="mt-4">
          <label className="label" htmlFor="md-c">Contrasts (one per line: Name = A - B; averages allowed)</label>
          <textarea id="md-c" data-testid="md-contrasts" className="field font-mono" rows={3} value={contrasts} onChange={(e) => setContrasts(e.target.value)} />
        </div>
        <button data-testid="submit-model" className="btn-primary mt-3" disabled={busy || !summary || !contrasts.trim()} onClick={submit}>{busy ? "Fitting…" : "Submit"}</button>
        <ErrorBox error={error} />
        {warnings.map((w, i) => <p key={i} className="mt-2 text-sm text-warn">⚠ {w}</p>)}
      </section>
      {runId && table && (
        <>
          <section className="card">
            <div className="mb-2 flex flex-wrap items-center gap-3 text-sm">
              <select aria-label="Contraste" className="field w-auto" value={contrast} onChange={(e) => setContrast(e.target.value)}>
                {contrastNames.map((c) => <option key={c}>{c}</option>)}
              </select>
              <span data-testid="md-significant">{sig.length} of {points.length} with FDR &lt; 0.05</span>
              {typeof corr === "number" && <span className="chip">intra-block correlation {corr.toFixed(3)}</span>}
              {fitted && <span className="chip" data-testid="md-method">{fitted}</span>}
              {model && <span className="chip">n = {String(model.rows[0]?.[model.columns.indexOf("n_samples")])}</span>}
            </div>
            {counts && (
              <div className="mb-2 flex gap-2 text-sm">
                {(["volcano", "ma"] as const).map((k) => (
                  <button key={k} data-testid={`plot-${k}`} className={plotKind === k ? "btn-primary" : "btn-ghost"} onClick={() => setPlotKind(k)}>{k === "ma" ? "MA plot" : "Volcano"}</button>
                ))}
              </div>
            )}
            <Volcano points={points} pThreshold={0.05} fcThreshold={1} useFdr palette="okabe_ito" title={contrast} onPick={setFeature} ma={plotKind === "ma"} />
            <div className="mt-3 flex flex-wrap gap-2 text-sm">
              <ImageOptions project={project} runId={runId} step={stepId} figure={`${plotKind}_${contrast}`} />
              <a className="btn-ghost" href={api.csvUrl(project, runId, `${stepId}__de.parquet`)} download>Download CSV</a>
            </div>
          </section>
          <section className="card">
            <div className="max-h-[420px] overflow-auto">
              <table className="w-full text-sm">
                <thead className="sticky top-0 bg-surface text-left text-muted"><tr><th className="py-1">Feature</th><th>log2FC</th><th>{hasCI ? "95 % CI" : "Statistic"}</th><th>P</th><th>FDR</th></tr></thead>
                <tbody>
                  {sig.slice(0, 200).map((d) => {
                    const r = table.rows.find((x) => String(x[0]) === d.id && String(x[1]) === contrast)!;
                    const i = (c: string) => table.columns.indexOf(c);
                    return (
                      <tr key={d.id} className="cursor-pointer border-t border-line hover:bg-elevated" onClick={() => setFeature(d.id)}>
                        <td className="py-1 font-mono">{d.id}</td><td>{d.logFC.toFixed(3)}</td>
                        <td>{hasCI ? `${Number(r[i("CI.L")]).toFixed(2)} – ${Number(r[i("CI.R")]).toFixed(2)}` : Number(r[i("stat")]).toFixed(2)}</td>
                        <td>{d.p.toExponential(2)}</td><td>{d.q.toExponential(2)}</td>
                      </tr>
                    );
                  })}
                </tbody>
              </table>
            </div>
          </section>
        </>
      )}
      {feature && runId && <FeatureView project={project} runId={runId} feature={feature} onClose={() => setFeature(null)} />}
    </div>
  );
}
