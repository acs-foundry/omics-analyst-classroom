import { useEffect, useState } from "react";
import { api, followJob, type Summary } from "../api";
import { ErrorBox, Help } from "../components/ErrorBox";

// Procesado de conteos (Transcriptomics): filtro de genes poco expresados y normalización TMM / VST.
function useBlock(project: string) {
  const [summary, setSummary] = useState<Summary | null>(null);
  useEffect(() => {
    api.summary(project).then(setSummary).catch(() => undefined);
  }, [project]);
  return summary?.blocks.find((b) => b.layer === "transcriptomica")?.name ?? summary?.blocks[0]?.name ?? "";
}

export function GeneFilterPage({ project, onDone }: { project: string; onDone: () => void }) {
  const block = useBlock(project);
  const [minCount, setMinCount] = useState(10);
  const [minTotal, setMinTotal] = useState(15);
  const [busy, setBusy] = useState(false);
  const [msg, setMsg] = useState<string | null>(null);
  const [error, setError] = useState<string | null>(null);
  const submit = async () => {
    setBusy(true);
    setError(null);
    setMsg(null);
    try {
      const run = await followJob((await api.upsertStep(project, "filter", "filter_expr", { block, min_count: minCount, min_total_count: minTotal })).job);
      const t = await api.result(project, run, "filter__kept.parquet");
      const kept = t.rows.filter((r) => r[t.columns.indexOf("kept")]).length;
      setMsg(`${kept} de ${t.n} genes se conservan.`);
      onDone();
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };
  return (
    <section className="card">
      <h2 className="mb-1 text-lg font-semibold">Filter lowly expressed genes</h2>
      <Help>filterByExpr (edgeR) conserva los genes con suficientes conteos en al menos tantas muestras como el grupo más pequeño. Quitar genes casi sin lecturas mejora la estimación de la varianza.</Help>
      <div className="flex flex-wrap items-end gap-3">
        <div>
          <label className="label" htmlFor="gf-mc">Min count (CPM-scaled)</label>
          <input id="gf-mc" type="number" className="field w-28" value={minCount} onChange={(e) => setMinCount(Number(e.target.value))} />
        </div>
        <div>
          <label className="label" htmlFor="gf-mt">Min total count</label>
          <input id="gf-mt" type="number" className="field w-28" value={minTotal} onChange={(e) => setMinTotal(Number(e.target.value))} />
        </div>
        <button data-testid="submit-genefilter" className="btn-primary" disabled={busy || !block} onClick={submit}>{busy ? "Filtering…" : "Submit"}</button>
      </div>
      {msg && <p className="mt-3 text-sm text-ok" data-testid="genefilter-ok">{msg}</p>}
      <ErrorBox error={error} />
    </section>
  );
}

export function CountNormPage({ project, onDone, onNext }: { project: string; onDone: () => void; onNext: () => void }) {
  const block = useBlock(project);
  const [method, setMethod] = useState("tmm");
  const [busy, setBusy] = useState(false);
  const [ok, setOk] = useState(false);
  const [error, setError] = useState<string | null>(null);
  const submit = async () => {
    setBusy(true);
    setError(null);
    setOk(false);
    try {
      await followJob((await api.upsertStep(project, "norm", "norm_counts", { block, method })).job);
      setOk(true);
      onDone();
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };
  return (
    <section className="card">
      <h2 className="mb-1 text-lg font-semibold">Normalization (counts)</h2>
      <Help>Para PCA, heatmaps y correlaciones se usan conteos normalizados en escala log. La expresión diferencial (voom, DESeq2, edgeR) trabaja siempre sobre los conteos crudos, que se conservan.</Help>
      {[["tmm", "TMM (edgeR) and log2-CPM"], ["vst", "Variance stabilizing transformation (DESeq2 VST)"]].map(([v, l]) => (
        <label key={v} className="flex items-center gap-2 py-0.5 text-sm">
          <input type="radio" name="cn" data-testid={`cn-${v}`} checked={method === v} onChange={() => setMethod(v)} /> {l}
        </label>
      ))}
      <div className="mt-4 flex gap-3">
        <button data-testid="submit-countnorm" className="btn-primary" disabled={busy || !block} onClick={submit}>{busy ? "Normalizing…" : "Normalize"}</button>
        {ok && <button data-testid="to-stats" className="btn-ghost" onClick={onNext}>Proceed to Statistics →</button>}
      </div>
      {ok && <p className="mt-3 text-sm text-ok" data-testid="norm-ok">Normalización aplicada y guardada en la receta.</p>}
      <ErrorBox error={error} />
    </section>
  );
}
