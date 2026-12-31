import { useEffect, useState } from "react";
import { api, followJob, type ResultTable, type Summary } from "../api";
import { ErrorBox, Help } from "../components/ErrorBox";
import { NormPlots } from "../components/NormPlots";

const SAMPLE = [
  ["none", "None"],
  ["sum", "Normalization by sum"],
  ["median", "Normalization by median"],
  ["median_log", "Median centering on log scale (after transformation; usual in proteomics)"],
  ["ref_sample", "Normalization by a reference sample (PQN)"],
  ["pqn", "Probabilistic Quotient Normalization (PQN, median reference)"],
  ["pqn_group", "Normalization by a pooled sample from group (group PQN)"],
  ["ref_feature", "Normalization by reference feature"],
  ["quantile", "Quantile normalization"],
];
const TRANSFORM = [
  ["none", "None"],
  ["log10", "Log transformation (base 10)"],
  ["log2", "Log transformation (base 2)"],
  ["sqrt", "Square root transformation (square root of data values)"],
  ["cube_root", "Cube root transformation (cube root of data values)"],
];
const SCALING = [
  ["none", "None"],
  ["mean_center", "Mean centering (mean-centered only)"],
  ["auto", "Auto scaling (mean-centered and divided by the standard deviation of each variable)"],
  ["pareto", "Pareto scaling (mean-centered and divided by the square root of the standard deviation)"],
  ["range", "Range scaling (mean-centered and divided by the range of each variable)"],
];

function Group({ title, name, options, value, onChange }: { title: string; name: string; options: string[][]; value: string; onChange: (v: string) => void }) {
  return (
    <fieldset className="rounded-xl border border-line p-3">
      <legend className="px-1 text-sm font-semibold">{title}</legend>
      {options.map(([id, label]) => (
        <label key={id} className="flex items-start gap-2 py-0.5 text-sm">
          <input className="mt-1" type="radio" name={name} data-testid={`${name}-${id}`} checked={value === id} onChange={() => onChange(id)} /> {label}
        </label>
      ))}
    </fieldset>
  );
}

export function NormalizationPage({ project, onDone, onNext }: { project: string; onDone: () => void; onNext: () => void }) {
  const [summary, setSummary] = useState<Summary | null>(null);
  const [samples, setSamples] = useState<{ sample_id: string; group: string }[]>([]);
  const [block, setBlock] = useState("");
  const [sampleNorm, setSampleNorm] = useState("median");
  const [refSample, setRefSample] = useState("");
  const [refGroup, setRefGroup] = useState("QC");
  const [refFeature, setRefFeature] = useState("");
  const [transform, setTransform] = useState("log2");
  const [scaling, setScaling] = useState("none");
  const [busy, setBusy] = useState(false);
  const [plots, setPlots] = useState<{ boxes: ResultTable; density: ResultTable } | null>(null);
  const [error, setError] = useState<string | null>(null);
  useEffect(() => {
    Promise.all([api.summary(project), api.samples(project)]).then(([s, smp]) => {
      setSummary(s);
      setSamples(smp);
      setRefSample(smp[0]?.sample_id ?? "");
      if (!s.qc) setRefGroup(Object.keys(s.groups)[0] ?? "");
      const first = s.blocks[0];
      if (first) {
        setBlock(first.name);
        if (first.prior_state !== "raw") {
          setSampleNorm("none");
          setTransform(first.prior_state === "log" ? "none" : "log2");
        }
      }
    }).catch((e) => setError(e.message));
  }, [project]);
  const normalize = async () => {
    setBusy(true);
    setPlots(null);
    setError(null);
    try {
      const params = { block, sample_norm: sampleNorm, transform, scaling, ref_sample: refSample, ref_group: refGroup, ref_feature: refFeature };
      const run = await followJob((await api.upsertStep(project, "norm", "normalize", params)).job);
      const [boxes, density] = await Promise.all([api.result(project, run, "norm__sample_boxes.parquet"), api.result(project, run, "norm__density.parquet")]);
      setPlots({ boxes, density });
      onDone();
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };
  const groups = summary ? Object.keys(summary.groups) : [];
  return (
    <div className="grid gap-6">
      <section className="card">
        <h2 className="mb-1 text-lg font-semibold">Normalization Overview</h2>
        <Help>Como en MetaboAnalyst: primero la normalización por muestra (corrige diferencias de dilución o carga), después la transformación y por último el escalado de cada variable.</Help>
        {summary && summary.blocks.length > 1 && (
          <div className="mb-3 max-w-xs">
            <label className="label" htmlFor="nblock">Block</label>
            <select id="nblock" className="field" value={block} onChange={(e) => setBlock(e.target.value)}>
              {summary.blocks.map((b) => <option key={b.name}>{b.name}</option>)}
            </select>
          </div>
        )}
        <div className="grid gap-4 xl:grid-cols-3">
          <div className="grid gap-2">
            <Group title="Sample normalization" name="sample" options={SAMPLE} value={sampleNorm} onChange={setSampleNorm} />
            {sampleNorm === "ref_sample" && (
              <select aria-label="Muestra de referencia" className="field" value={refSample} onChange={(e) => setRefSample(e.target.value)}>
                {samples.map((s) => <option key={s.sample_id}>{s.sample_id}</option>)}
              </select>
            )}
            {sampleNorm === "pqn_group" && (
              <select aria-label="Grupo de referencia" className="field" value={refGroup} onChange={(e) => setRefGroup(e.target.value)}>
                {groups.map((g) => <option key={g}>{g}</option>)}
              </select>
            )}
            {sampleNorm === "ref_feature" && (
              <input aria-label="Feature de referencia" className="field" placeholder="id del estándar interno" value={refFeature} onChange={(e) => setRefFeature(e.target.value)} />
            )}
          </div>
          <Group title="Data transformation" name="transform" options={TRANSFORM} value={transform} onChange={setTransform} />
          <Group title="Data scaling" name="scaling" options={SCALING} value={scaling} onChange={setScaling} />
        </div>
        <div className="mt-4 flex gap-3">
          <button data-testid="normalize" className="btn-primary" disabled={busy || !block} onClick={normalize}>{busy ? "Normalizing…" : "Normalize"}</button>
          {plots && <button data-testid="to-stats" className="btn-ghost" onClick={onNext}>Proceed to Statistics →</button>}
        </div>
        {plots && <p className="mt-3 text-sm text-ok" data-testid="norm-ok">Normalización aplicada y guardada en la receta.</p>}
        <ErrorBox error={error} />
      </section>
      {plots && (
        <section className="card">
          <h3 className="mb-2 font-semibold">View result</h3>
          <NormPlots boxes={plots.boxes} density={plots.density} />
        </section>
      )}
    </div>
  );
}
