import { useEffect, useState } from "react";
import { api, followJob, type Summary } from "../api";
import { ErrorBox, Help } from "../components/ErrorBox";

const FILTERS: [string, string][] = [
  ["none", "None (less than 5000 features)"],
  ["iqr", "Interquantile range (IQR)"],
  ["sd", "Standard deviation (SD)"],
  ["mad", "Median absolute deviation (MAD)"],
  ["rsd", "Relative standard deviation (RSD = SD/mean)"],
  ["nrsd", "Non-parametric relative standard deviation (MAD/median)"],
  ["mean", "Mean intensity value"],
  ["median", "Median intensity value"],
];

export function DataFilterPage({ project, onDone }: { project: string; onDone: () => void }) {
  const [summary, setSummary] = useState<Summary | null>(null);
  const [block, setBlock] = useState("");
  const [qcOn, setQcOn] = useState(true);
  const [qcRsd, setQcRsd] = useState(25);
  const [minPep, setMinPep] = useState(0);
  const [filterBy, setFilterBy] = useState("iqr");
  const [auto, setAuto] = useState(true);
  const [pct, setPct] = useState(10);
  const [busy, setBusy] = useState(false);
  const [msg, setMsg] = useState<string | null>(null);
  const [error, setError] = useState<string | null>(null);
  useEffect(() => {
    api.summary(project).then((s) => {
      setSummary(s);
      if (s.blocks[0]) setBlock(s.blocks[0].name);
      if (!s.qc) setQcOn(false);
    }).catch((e) => setError(e.message));
  }, [project]);
  const submit = async () => {
    setBusy(true);
    setMsg(null);
    setError(null);
    try {
      const params = { block, qc_rsd: qcOn ? qcRsd : 100, min_peptides: minPep, filter_by: filterBy, filter_pct: auto ? -1 : pct };
      const run = await followJob((await api.upsertStep(project, "filter", "filter_features", params)).job);
      const t = await api.result(project, run, "filter__filter.parquet");
      const ri = t.columns.indexOf("removed_by");
      const byQc = t.rows.filter((r) => r[ri] === "qc_rsd").length;
      const byPep = t.rows.filter((r) => r[ri] === "min_peptides").length;
      const byVar = t.rows.filter((r) => r[ri] && r[ri] !== "qc_rsd" && r[ri] !== "min_peptides").length;
      setMsg(`${byPep} features quitadas por péptidos, ${byQc} por RSD en QC y ${byVar} por ${filterBy}; quedan ${t.n - byQc - byVar - byPep}.`);
      onDone();
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };
  return (
    <section className="card">
      <h2 className="mb-1 text-lg font-semibold">Data Filtering</h2>
      <Help>
        El filtrado quita variables poco fiables (muy variables en las QC) o poco informativas (casi constantes o de
        intensidad muy baja). Con «automático» se usan las reglas de MetaboAnalyst: 5 % si hay menos de 250 features,
        10 % hasta 500, 25 % hasta 1000 y 40 % por encima.
      </Help>
      {summary && summary.blocks.length > 1 && (
        <select aria-label="Bloque" className="field mb-3 max-w-xs" value={block} onChange={(e) => setBlock(e.target.value)}>
          {summary.blocks.map((b) => <option key={b.name}>{b.name}</option>)}
        </select>
      )}
      <fieldset className="mb-3 rounded-xl border border-line p-3">
        <legend className="px-1 text-sm font-semibold">Reliability filter (QC samples)</legend>
        <label className="flex flex-wrap items-center gap-2 text-sm">
          <input type="checkbox" disabled={!summary?.qc} checked={qcOn} onChange={(e) => setQcOn(e.target.checked)} />
          Filter features if their RSDs are &gt;
          <input type="number" min={0} max={100} className="field w-20 py-1" value={qcRsd} onChange={(e) => setQcRsd(Number(e.target.value))} />
          % in QC samples {!summary?.qc && <span className="text-muted">(no hay muestras QC)</span>}
        </label>
      </fieldset>
      <fieldset className="mb-3 rounded-xl border border-line p-3">
        <legend className="px-1 text-sm font-semibold">Proteomics: minimum number of peptides</legend>
        <label className="flex flex-wrap items-center gap-2 text-sm">
          Remove proteins identified with fewer than
          <input type="number" data-testid="flt-minpep" min={0} max={50} className="field w-20 py-1" value={minPep} onChange={(e) => setMinPep(Number(e.target.value))} />
          peptides (0 = off; needs a protein table with peptide counts, e.g. Proteome Discoverer, FragPipe, MaxQuant)
        </label>
      </fieldset>
      <fieldset className="rounded-xl border border-line p-3">
        <legend className="px-1 text-sm font-semibold">Variance or abundance filter</legend>
        {FILTERS.map(([id, label]) => (
          <label key={id} className="flex items-center gap-2 py-0.5 text-sm">
            <input type="radio" name="flt" data-testid={`flt-${id}`} checked={filterBy === id} onChange={() => setFilterBy(id)} /> {label}
          </label>
        ))}
        <div className="mt-2 flex flex-wrap items-center gap-2 text-sm">
          <label className="flex items-center gap-2"><input type="checkbox" checked={auto} onChange={(e) => setAuto(e.target.checked)} /> Automatic %</label>
          {!auto && (
            <label className="flex items-center gap-2">
              Filter out <input type="number" min={0} max={90} className="field w-20 py-1" value={pct} onChange={(e) => setPct(Number(e.target.value))} /> % of features
            </label>
          )}
        </div>
      </fieldset>
      <button data-testid="submit-filter" className="btn-primary mt-4" disabled={busy || !block} onClick={submit}>{busy ? "Filtering…" : "Submit"}</button>
      {msg && <p className="mt-3 text-sm text-ok" data-testid="filter-ok">{msg}</p>}
      <ErrorBox error={error} />
    </section>
  );
}
