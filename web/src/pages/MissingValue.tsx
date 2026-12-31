import { useEffect, useState } from "react";
import { api, followJob, type Summary } from "../api";
import { ErrorBox, Help } from "../components/ErrorBox";
import { useProfile } from "../profile";

const METHODS: [string, string][] = [
  ["none", "Keep missing values (limma and t-tests handle them; no imputation)"],
  ["lod", "Replace by LoDs (1/5 of the minimum positive value of each variable)"],
  ["min", "Replace by column (feature) min"],
  ["mean", "Replace by column (feature) mean"],
  ["median", "Replace by column (feature) median"],
  ["exclude", "Exclude variables with missing values"],
  ["knn_feature", "Estimate missing values using KNN (feature-wise)"],
  ["knn_sample", "Estimate missing values using KNN (sample-wise)"],
  ["ppca", "Estimate missing values using Probabilistic PCA (PPCA)"],
  ["bpca", "Estimate missing values using Bayesian PCA (BPCA)"],
  ["svd", "Estimate missing values using Singular Value Decomposition (SVD)"],
  ["qrilc", "QRILC (left-censored, recommended for proteomics)"],
  ["minprob", "MinProb (left-censored, Perseus-like)"],
];

export function MissingValuePage({ project, onDone }: { project: string; onDone: () => void }) {
  const profile = useProfile();
  const [summary, setSummary] = useState<Summary | null>(null);
  const [block, setBlock] = useState("");
  const [removeOn, setRemoveOn] = useState(true);
  const [pct, setPct] = useState(50);
  const [zeros, setZeros] = useState(true);
  const [groupOn, setGroupOn] = useState(false);
  const [groupFracText, setGroupFracText] = useState("2/3");
  // admite fracciones exactas («2/3») o decimales: 0.67 no es 2/3 (con 3 muestras por grupo exigiría las 3)
  const groupFrac = parseFraction(groupFracText);
  const [method, setMethod] = useState("lod");
  const [busy, setBusy] = useState(false);
  const [msg, setMsg] = useState<string | null>(null);
  const [error, setError] = useState<string | null>(null);
  useEffect(() => {
    api.summary(project).then((s) => {
      setSummary(s);
      if (s.blocks[0]) {
        setBlock(s.blocks[0].name);
        if (s.blocks[0].layer === "proteomica") setMethod("qrilc");
      }
    }).catch((e) => setError(e.message));
  }, [project]);
  const current = summary?.blocks.find((b) => b.name === block);
  const isLogClassroom = Boolean(
    profile.active && current && (current.prior_state === "log" || current.prior_state === "log2"),
  );
  const submit = async () => {
    setBusy(true);
    setMsg(null);
    setError(null);
    try {
      if (isLogClassroom) {
        if (groupOn) {
          await followJob((await api.upsertStep(project, "mfilter", "filter_missing_by_group", { block, min_fraction: groupFrac })).job);
        } else {
          await api.deleteStep(project, "mfilter");
        }
        const run = await followJob((await api.upsertStep(project, "missing", "impute_minprob", { block })).job);
        const t = await api.result(project, run, "missing__imputed.parquet");
        const ni = t.columns.indexOf("n_imputed");
        const totalImp = t.rows.reduce((acc, r) => acc + Number(r[ni] ?? 0), 0);
        setMsg(`Bloque en escala log2: ${totalImp} valores imputados con MinProb${groupOn ? " (tras filtro por grupo)" : ""}.`);
        onDone();
        return;
      }
      const run = await followJob((await api.upsertStep(project, "missing", "missing_values", { block, zeros_as_missing: zeros, remove_pct: removeOn ? pct : 100, group_min_fraction: groupOn ? groupFrac : 0, method })).job);
      const t = await api.result(project, run, "missing__missing.parquet");
      const ri = t.columns.indexOf("removed");
      const removed = t.rows.filter((r) => r[ri]).length;
      setMsg(`${removed} features eliminadas por faltantes; el resto se ha estimado con ${method}.`);
      onDone();
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };
  return (
    <section className="card">
      <h2 className="mb-1 text-lg font-semibold">Missing value estimation</h2>
      <Help>
        Muchas herramientas posteriores no admiten faltantes. Primero se quitan las variables con demasiados huecos y
        después se estiman los restantes. Se aplica sobre los datos sin transformar, antes de Normalization.
        {current && <> Bloque <b>{current.name}</b>: {current.missing_pct} % de faltantes y {current.zeros} ceros.</>}
      </Help>
      {summary && summary.blocks.length > 1 && (
        <select aria-label="Bloque" className="field mb-3 max-w-xs" value={block} onChange={(e) => setBlock(e.target.value)}>
          {summary.blocks.map((b) => <option key={b.name}>{b.name}</option>)}
        </select>
      )}
      <fieldset className="mb-3 rounded-xl border border-line p-3">
        <legend className="px-1 text-sm font-semibold">Step 1. Remove features with too many missing values</legend>
        {!isLogClassroom && (
          <label className="flex flex-wrap items-center gap-2 text-sm">
            <input type="checkbox" checked={removeOn} onChange={(e) => setRemoveOn(e.target.checked)} />
            Remove features with &gt;
            <input type="number" min={0} max={100} className="field w-20 py-1" value={pct} onChange={(e) => setPct(Number(e.target.value))} />
            % missing values
          </label>
        )}
        <label className={`${isLogClassroom ? "" : "mt-2 "}flex flex-wrap items-center gap-2 text-sm`}>
          <input type="checkbox" data-testid="mv-group" checked={groupOn} onChange={(e) => setGroupOn(e.target.checked)} />
          Keep only features present in at least
          <input type="text" data-testid="mv-group-frac" aria-label="Minimum fraction per group" className="field w-20 py-1" value={groupFracText} onChange={(e) => setGroupFracText(e.target.value)} />
          of the samples of every group (e.g. 2/3, 1/2 or 0.75)
        </label>
        {!isLogClassroom && (
          <label className="mt-2 flex items-center gap-2 text-sm">
            <input type="checkbox" checked={zeros} onChange={(e) => setZeros(e.target.checked)} /> Treat zeros and negative values as missing
          </label>
        )}
      </fieldset>
      <fieldset className="rounded-xl border border-line p-3">
        <legend className="px-1 text-sm font-semibold">Step 2. Estimate the remaining missing values</legend>
        {isLogClassroom ? (
          <label className="flex items-center gap-2 py-0.5 text-sm">
            <input type="radio" name="mv" data-testid="mv-minprob" checked readOnly /> MinProb (left-censored, Perseus-like, escala log2)
          </label>
        ) : (
          METHODS.map(([id, label]) => (
            <label key={id} className="flex items-center gap-2 py-0.5 text-sm">
              <input type="radio" name="mv" data-testid={`mv-${id}`} checked={method === id} onChange={() => setMethod(id)} /> {label}
            </label>
          ))
        )}
      </fieldset>
      <button data-testid="submit-missing" className="btn-primary mt-4" disabled={busy || !block || (groupOn && Number.isNaN(groupFrac))} onClick={submit}>{busy ? "Processing…" : "Process"}</button>
      {msg && <p className="mt-3 text-sm text-ok" data-testid="missing-ok">{msg}</p>}
      <ErrorBox error={error} />
    </section>
  );
}

export function parseFraction(t: string): number {
  const m = t.trim().match(/^(\d+)\s*\/\s*(\d+)$/);
  const v = m ? Number(m[1]) / Number(m[2]) : Number(t.replace(",", "."));
  return Number.isFinite(v) && v >= 0 && v <= 1 ? v : NaN;
}
