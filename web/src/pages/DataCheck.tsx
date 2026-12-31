import { useCallback, useEffect, useMemo, useState } from "react";
import { api, type Project, type Summary, type Validation } from "../api";
import { ErrorBox, Help } from "../components/ErrorBox";

const ROLE_OPTIONS = ["sample_id", "design:group", "design:batch", "design:pairing", "design:time", "clinical:covariate", "clinical:outcome", "ignore"];

export function DataCheckPage({ project, onProceed }: { project: string; onProceed: () => void }) {
  const [summary, setSummary] = useState<Summary | null>(null);
  const [proj, setProj] = useState<Project | null>(null);
  const [states, setStates] = useState<Record<string, string>>({});
  const [changes, setChanges] = useState<Record<string, string>>({});
  const [validation, setValidation] = useState<Validation | null>(null);
  const [showRoles, setShowRoles] = useState(false);
  const [error, setError] = useState<string | null>(null);
  const load = useCallback(async () => {
    const [s, p] = await Promise.all([api.summary(project), api.project(project)]);
    setSummary(s);
    setProj(p);
    setStates(Object.fromEntries(s.blocks.map((b) => [b.name, b.prior_state])));
  }, [project]);
  useEffect(() => {
    load().catch((e) => setError(e.message));
  }, [load]);
  const columns = useMemo(() => {
    const out: { col: string; role: string }[] = [];
    proj?.tables?.forEach((t) =>
      Object.entries(t.roles).forEach(([role, cols]) => {
        if (role.startsWith("assay:")) return;
        (Array.isArray(cols) ? cols : [cols as string]).forEach((c) => out.push({ col: c, role }));
      }),
    );
    return out;
  }, [proj]);
  const proceed = async () => {
    setError(null);
    try {
      await api.confirmRoles(project, { columns: changes, prior_state: states });
      const v = await api.validate(project);
      setValidation(v);
      if (v.valid) onProceed();
    } catch (e) {
      setError((e as Error).message);
    }
  };
  if (!summary) return <section className="card text-sm text-muted">Leyendo los datos…</section>;
  const nSamples = Math.max(0, ...summary.blocks.map((b) => b.n_samples));
  return (
    <div className="grid gap-6">
      <section className="card">
        <h2 className="mb-1 text-lg font-semibold">Data Integrity Check</h2>
        <Help>Revisa el resumen. Al pulsar Proceed se confirman los roles de las columnas y el estado previo de cada bloque.</Help>
        <ul className="grid gap-1 text-sm" data-testid="integrity">
          <li>Samples: <b>{nSamples}</b> · Organism: <b>{summary.organism}</b> · Sensitivity: <b>{summary.sensitivity}</b></li>
          <li>
            Groups:{" "}
            {Object.entries(summary.groups).map(([g, n]) => (
              <span key={g} className="chip mr-1">{g} · {n}</span>
            ))}
            {Object.keys(summary.groups).length === 0 && <span className="text-bad">no hay columna de grupo</span>}
          </li>
          {(summary.qc > 0 || summary.blank > 0) && <li>QC samples: <b>{summary.qc}</b> · Blank samples: <b>{summary.blank}</b></li>}
          {summary.clinical.length > 0 && <li>Clinical variables: {summary.clinical.join(", ")}</li>}
        </ul>
        <ul className="mt-3 grid gap-1 text-sm" data-testid="checks">
          {summary.checks.map((c, k) => (
            <li key={k} className={c.level === "warn" ? "text-warn" : c.level === "ok" ? "text-ok" : "text-muted"}>
              {c.level === "warn" ? "⚠" : c.level === "ok" ? "✓" : "•"} {c.text}
            </li>
          ))}
        </ul>
        <div className="mt-4 overflow-x-auto">
          <table className="w-full text-sm">
            <thead className="text-left text-muted"><tr><th className="py-1">Block</th><th>Layer</th><th>Features</th><th>Samples</th><th>Missing</th><th>Zeros</th><th>Data state</th></tr></thead>
            <tbody>
              {summary.blocks.map((b) => (
                <tr key={b.name} className="border-t border-line">
                  <td className="py-1.5 font-mono">{b.name}</td>
                  <td>{b.layer}</td>
                  <td>{b.n_features}</td>
                  <td>{b.n_samples}</td>
                  <td>{b.missing_pct} %</td>
                  <td>{b.zeros}</td>
                  <td>
                    <select aria-label={`estado de ${b.name}`} className="field w-52 py-1" value={states[b.name] ?? b.prior_state} onChange={(e) => setStates({ ...states, [b.name]: e.target.value })}>
                      <option value="raw">raw (linear values)</option>
                      <option value="log">already log-transformed</option>
                      <option value="normalized">normalized by the facility</option>
                    </select>
                  </td>
                </tr>
              ))}
            </tbody>
          </table>
        </div>
        {columns.length > 0 && (
          <div className="mt-4">
            <button className="text-sm text-accent underline" onClick={() => setShowRoles(!showRoles)}>
              {showRoles ? "Ocultar" : "Revisar"} los roles de las columnas ({columns.length})
            </button>
            {showRoles && (
              <table className="mt-2 w-full max-w-xl text-sm">
                <tbody>
                  {columns.map(({ col, role }) => (
                    <tr key={col} className="border-t border-line">
                      <td className="py-1 font-mono">{col}</td>
                      <td>
                        <select aria-label={`rol de ${col}`} className="field py-1" value={changes[col] ?? role} onChange={(e) => setChanges({ ...changes, [col]: e.target.value })}>
                          {ROLE_OPTIONS.map((o) => <option key={o}>{o}</option>)}
                        </select>
                      </td>
                    </tr>
                  ))}
                </tbody>
              </table>
            )}
          </div>
        )}
        {validation && !validation.valid && (
          <div className="mt-3 grid gap-2 text-sm">
            {validation.issues.map((i, k) => (
              <div key={k} className="rounded-xl border border-bad/30 bg-bad/5 p-2"><b>{i.type}</b> {i.message}</div>
            ))}
          </div>
        )}
        {validation?.warnings.map((w, k) => (
          <div key={k} className="mt-2 rounded-xl border border-warn/30 bg-warn/5 p-2 text-sm"><b>{w.type}</b> {w.message}</div>
        ))}
        <button data-testid="proceed" className="btn-primary mt-4" onClick={proceed}>Proceed</button>
        <ErrorBox error={error} />
      </section>
    </div>
  );
}
