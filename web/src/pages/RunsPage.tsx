import { useEffect, useState } from "react";
import { api } from "../api";
import { ErrorBox, Help } from "../components/ErrorBox";

// T40: historial de runs y comparación de dos.
interface Cmp {
  a: string; b: string;
  steps: { id: string; module: string; status: string; params?: Record<string, { a: unknown; b: unknown }>; results_changed?: string[] }[];
  de: { step: string; contrast: string; n_sig_a: number; n_sig_b: number; n_sig_both: number; n_common: number; logfc_r: number | null }[];
}
const show = (v: unknown) => (typeof v === "string" ? v : JSON.stringify(v));

export function RunsPage({ project }: { project: string }) {
  const [runs, setRuns] = useState<{ run_id: string; created: string; confirmatory?: boolean }[]>([]);
  const [a, setA] = useState("");
  const [b, setB] = useState("");
  const [cmp, setCmp] = useState<Cmp | null>(null);
  const [error, setError] = useState<string | null>(null);
  useEffect(() => {
    api.runs(project).then((r) => {
      setRuns(r);
      if (r.length >= 2) {
        setB(r[0].run_id);
        setA(r[1].run_id);
      }
    }).catch((e) => setError(e.message));
  }, [project]);
  const compare = async () => {
    setError(null);
    try {
      const r = await fetch(`/api/projects/${project}/compare?a=${a}&b=${b}`);
      const j = await r.json();
      if (!r.ok) throw new Error(j.detail ?? r.statusText);
      setCmp(j);
    } catch (e) {
      setError((e as Error).message);
    }
  };
  const changed = cmp?.steps.filter((s) => s.status !== "same") ?? [];
  return (
    <div className="grid gap-6">
      <section className="card">
        <h2 className="mb-1 text-lg font-semibold">Runs</h2>
        <Help>Cada Submit crea un run inmutable (receta, resultados, figuras y commands.R). Elige dos para ver qué cambió: pasos, parámetros, resultados y, en los diferenciales comunes, cuántos significativos comparten y cuánto se parecen los log2FC.</Help>
        <div className="flex flex-wrap items-end gap-3">
          <label className="text-sm">Run A <select data-testid="run-a" className="field ml-1 w-auto" value={a} onChange={(e) => setA(e.target.value)}>{runs.map((r) => <option key={r.run_id} value={r.run_id}>{r.run_id}</option>)}</select></label>
          <label className="text-sm">Run B <select data-testid="run-b" className="field ml-1 w-auto" value={b} onChange={(e) => setB(e.target.value)}>{runs.map((r) => <option key={r.run_id} value={r.run_id}>{r.run_id}</option>)}</select></label>
          <button data-testid="compare-runs" className="btn-primary" disabled={!a || !b || a === b} onClick={compare}>Compare</button>
        </div>
        <ErrorBox error={error} />
        <div className="mt-4 max-h-60 overflow-auto">
          <table className="w-full text-sm" data-testid="runs-table">
            <thead className="text-left text-muted"><tr><th className="py-1">Run</th><th>Created</th><th>Confirmatory</th></tr></thead>
            <tbody>{runs.map((r) => <tr key={r.run_id} className="border-t border-line"><td className="py-1 font-mono">{r.run_id}</td><td>{r.created}</td><td>{r.confirmatory ? "yes" : ""}</td></tr>)}</tbody>
          </table>
        </div>
      </section>
      {cmp && (
        <section className="card" data-testid="compare-result">
          <h3 className="mb-2 font-semibold">{changed.length} steps differ</h3>
          <table className="w-full text-sm">
            <thead className="text-left text-muted"><tr><th className="py-1">Step</th><th>Module</th><th>Status</th><th>Parameters (A → B)</th><th>Results changed</th></tr></thead>
            <tbody>
              {cmp.steps.map((s) => (
                <tr key={s.id} className="border-t border-line align-top">
                  <td className="py-1 font-mono">{s.id}</td><td>{s.module}</td>
                  <td><span className={`chip ${s.status === "same" ? "" : "text-warn"}`}>{s.status}</span></td>
                  <td className="text-xs">{Object.entries(s.params ?? {}).map(([k, v]) => <div key={k}><b>{k}</b>: {show(v.a)} → {show(v.b)}</div>)}</td>
                  <td className="text-xs">{(s.results_changed ?? []).join(", ")}</td>
                </tr>
              ))}
            </tbody>
          </table>
          {cmp.de.length > 0 && (
            <table className="mt-4 w-full text-sm" data-testid="compare-de">
              <thead className="text-left text-muted"><tr><th className="py-1">Differential</th><th>Contrast</th><th>FDR&lt;0.05 A</th><th>FDR&lt;0.05 B</th><th>In both</th><th>r(log2FC)</th></tr></thead>
              <tbody>{cmp.de.map((d) => <tr key={`${d.step}-${d.contrast}`} className="border-t border-line"><td className="py-1 font-mono">{d.step}</td><td>{d.contrast}</td><td>{d.n_sig_a}</td><td>{d.n_sig_b}</td><td>{d.n_sig_both}</td><td>{d.logfc_r == null ? "—" : d.logfc_r.toFixed(4)}</td></tr>)}</tbody>
            </table>
          )}
        </section>
      )}
    </div>
  );
}
