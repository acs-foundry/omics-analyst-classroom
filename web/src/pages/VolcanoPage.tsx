import { useEffect, useMemo, useState } from "react";
import { api, followJob, type ResultTable, type Summary } from "../api";
import { ErrorBox, Help } from "../components/ErrorBox";
import { FeatureView } from "../components/FeatureView";
import { ImageOptions } from "../components/ImageOptions";
import { Volcano, type VolcanoPoint } from "../components/Volcano";

interface Manifest {
  style?: { palette: string };
  steps: { id: string; module: string; outputs: Record<string, { file: string }>; figures?: Record<string, string[]> }[];
}

export function VolcanoPage({ project, onDone }: { project: string; onDone: () => void }) {
  const [summary, setSummary] = useState<Summary | null>(null);
  const [groupA, setGroupA] = useState("");
  const [groupB, setGroupB] = useState("");
  const [fc, setFc] = useState(2);
  const [p, setP] = useState(0.1);
  const [pType, setPType] = useState<"raw" | "fdr">("raw");
  const [busy, setBusy] = useState(false);
  const [runId, setRunId] = useState<string | null>(null);
  const [table, setTable] = useState<ResultTable | null>(null);
  const [figures, setFigures] = useState<string[]>([]);
  const [deFile, setDeFile] = useState("");
  const [palette, setPalette] = useState("okabe_ito");
  const [error, setError] = useState<string | null>(null);
  const [feature, setFeature] = useState<string | null>(null);
  useEffect(() => {
    api.summary(project).then((s) => {
      setSummary(s);
      const groups = Object.keys(s.groups).filter((g) => g !== "QC" && g !== "BLANK").sort();
      setGroupA(groups[0] ?? "");
      setGroupB(groups[1] ?? "");
    }).catch((e) => setError(e.message));
  }, [project]);
  const groups = summary ? Object.keys(summary.groups).filter((g) => g !== "QC" && g !== "BLANK").sort() : [];

  const submit = async () => {
    if (!summary) return;
    setBusy(true);
    setError(null);
    try {
      const block = summary.blocks[0].name;
      const contrast = `${groupB}_vs_${groupA} = ${groupB} - ${groupA}`;
      const { job } = await api.upsertStep(project, "volcano", "de_limma", { block, contrasts: [contrast], fdr: pType === "fdr" ? p : 0.05 });
      const run = await followJob(job);
      const man = (await api.manifest(project, run)) as unknown as Manifest;
      const st = man.steps.find((s) => s.id === "volcano")!;
      setPalette(man.style?.palette ?? "okabe_ito");
      setFigures(Object.values(st.figures ?? {}).flat().map((f) => f.replace(/^figures\//, "")));
      const f = st.outputs.de.file.replace(/^results\//, "");
      setDeFile(f);
      setTable(await api.result(project, run, f));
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
    return table.rows.map((r) => ({ id: String(r[i("feature_id")]), logFC: Number(r[i("logFC")]), p: Number(r[i("P.Value")]), q: Number(r[i("adj.P.Val")]) }));
  }, [table]);
  const lfc = Math.log2(fc);
  const sig = points.filter((d) => (pType === "fdr" ? d.q : d.p) < p && Math.abs(d.logFC) >= lfc).sort((a, b) => a.p - b.p);

  return (
    <div className="grid gap-6">
      <section className="card">
        <h2 className="mb-1 text-lg font-semibold">Volcano plot</h2>
        <Help>Combina el fold change y la significación (moderated t-test de limma). Elige los dos grupos y los umbrales; Submit guarda el análisis en la receta.</Help>
        <div className="flex flex-wrap items-end gap-3">
          <div>
            <label className="label" htmlFor="ga">Group A (reference)</label>
            <select id="ga" data-testid="group-a" className="field" value={groupA} onChange={(e) => setGroupA(e.target.value)}>
              {groups.map((g) => <option key={g}>{g}</option>)}
            </select>
          </div>
          <div>
            <label className="label" htmlFor="gb">Group B</label>
            <select id="gb" data-testid="group-b" className="field" value={groupB} onChange={(e) => setGroupB(e.target.value)}>
              {groups.map((g) => <option key={g}>{g}</option>)}
            </select>
          </div>
          <div>
            <label className="label" htmlFor="fc">Fold change threshold</label>
            <input id="fc" type="number" min="1" step="0.1" className="field w-28" value={fc} onChange={(e) => setFc(Number(e.target.value))} />
          </div>
          <div>
            <label className="label" htmlFor="pthr">P-value threshold</label>
            <input id="pthr" type="number" min="0.0001" max="1" step="0.01" className="field w-28" value={p} onChange={(e) => setP(Number(e.target.value))} />
          </div>
          <div>
            <label className="label" htmlFor="ptype">P-value type</label>
            <select id="ptype" className="field" value={pType} onChange={(e) => setPType(e.target.value as "raw" | "fdr")}>
              <option value="raw">Raw</option>
              <option value="fdr">FDR</option>
            </select>
          </div>
          <button data-testid="submit" className="btn-primary" disabled={busy || !groupA || !groupB || groupA === groupB} onClick={submit}>{busy ? "Running…" : "Submit"}</button>
        </div>
        <ErrorBox error={error} />
      </section>
      {runId && (
        <>
          <section className="card">
            <div className="mb-2 text-sm text-muted" data-testid="n-significant">
              {sig.length} significant features of {points.length}
            </div>
            <Volcano points={points} pThreshold={p} fcThreshold={fc} useFdr={pType === "fdr"} palette={palette} title={`${groupB} vs ${groupA}`} onPick={setFeature} />
            <div className="mt-3 flex flex-wrap gap-2 text-sm">
              {figures.filter((f) => !f.endsWith(".json")).map((f) => (
                <a key={f} className="btn-ghost" href={api.figureUrl(project, runId, f)} download>Download {f.split(".").pop()?.toUpperCase()}</a>
              ))}
              <ImageOptions project={project} runId={runId} step="volcano" figure={`volcano_${groupB}_vs_${groupA}`} />
              <a className="btn-ghost" data-testid="csv" href={api.csvUrl(project, runId, deFile)} download>Download CSV</a>
            </div>
          </section>
          <section className="card">
            <h3 className="mb-2 font-semibold">Important features</h3>
            <div className="overflow-x-auto">
              <table className="w-full text-sm" data-testid="results-table">
                <thead className="text-left text-muted"><tr><th className="py-1">Feature</th><th>FC</th><th>log2(FC)</th><th>raw.pval</th><th>FDR</th></tr></thead>
                <tbody>
                  {sig.slice(0, 100).map((d) => (
                    <tr key={d.id} className="cursor-pointer border-t border-line hover:bg-elevated" onClick={() => setFeature(d.id)}>
                      <td className="py-1 font-mono">{d.id}</td>
                      <td>{(2 ** d.logFC).toFixed(3)}</td>
                      <td className={d.logFC > 0 ? "text-bad" : "text-accent"}>{d.logFC.toFixed(3)}</td>
                      <td>{d.p.toExponential(2)}</td>
                      <td>{d.q.toExponential(2)}</td>
                    </tr>
                  ))}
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
