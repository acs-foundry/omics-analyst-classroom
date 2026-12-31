import { useEffect, useState } from "react";
import { api, type Json } from "../api";
import { ErrorBox, Help } from "../components/ErrorBox";

interface MetricDef {
  metric_id: string;
  title: string;
  category: string;
  description: string;
  default_scope: string;
  sql: string;
  notes?: string;
}

interface SqlResult {
  metric_id?: string;
  columns?: string[];
  rows?: (unknown[] | Record<string, unknown>)[];
  row_count?: number;
  elapsed_ms?: number;
  executed_sql?: string;
  sql?: string;
  privacy_scope?: string;
  privacy_audit?: {
    scope?: string;
    attached_overlays?: { pack_id: string; layer: string; data_tier: string; attached: boolean; reason?: string }[];
    excluded_overlays?: { pack_id: string; reason?: string }[];
  };
  warnings?: string[];
  scientific_warnings?: { rule_id?: string; severity?: string; message?: string; recommendation?: string }[];
  sql_executed?: string;
}

const SAMPLE_QUERIES = [
  {
    label: "KB inventory by layer",
    sql: "SELECT layer, data_tier, ip_tier, COUNT(*) AS packs, SUM(study_count) AS studies, SUM(signature_count) AS sigs FROM kb_pack_manifests GROUP BY layer, data_tier, ip_tier",
  },
  {
    label: "Top altered druggable targets",
    sql: "SELECT entity_symbol, omic_layer, study_id, effect_size, fdr, p_value, direction FROM kb_molecular_signatures WHERE COALESCE(fdr, p_value) < 0.05 ORDER BY ABS(COALESCE(effect_size, 0)) DESC LIMIT 50",
  },
  {
    label: "Published literature articles",
    sql: "SELECT pmid, doi, title, journal, year FROM lit_published_articles ORDER BY year DESC LIMIT 50",
  },
];

function rowToCells(columns: string[], row: unknown[] | Record<string, unknown>): unknown[] {
  if (Array.isArray(row)) return row;
  return columns.map((c) => row[c]);
}

function toCsv(columns: string[], rows: (unknown[] | Record<string, unknown>)[]): string {
  const esc = (v: unknown) => {
    const s = v == null ? "" : String(v);
    const safe = /^[=+\-@\t\r]/.test(s) ? `'${s}` : s;
    return /[",\n]/.test(safe) ? `"${safe.replace(/"/g, '""')}"` : safe;
  };
  return [columns.map(esc).join(","), ...rows.map((r) => rowToCells(columns, r).map(esc).join(","))].join("\n");
}

export function KbSqlPage({ onBack }: { onBack?: () => void }) {
  const [tab, setTab] = useState<"metrics" | "sql" | "literature" | "ontology">("metrics");
  const [scope, setScope] = useState<"all" | "public_only" | "layer2_only">("all");
  const [ontology, setOntology] = useState<Json | null>(null);
  const [audit, setAudit] = useState<Json | null>(null);
  const [sqlText, setSqlText] = useState(SAMPLE_QUERIES[0].sql);
  const [result, setResult] = useState<SqlResult | null>(null);
  const [litQuery, setLitQuery] = useState("");
  const [litColl, setLitColl] = useState("");
  const [litSource, setLitSource] = useState("");
  const [litResult, setLitResult] = useState<Json | null>(null);
  const [busy, setBusy] = useState(false);
  const [error, setError] = useState<string | null>(null);

  useEffect(() => {
    api.kbOntology().then(setOntology).catch((e) => setError((e as Error).message));
    api.kbAudit(20).then(setAudit).catch(() => undefined);
  }, []);

  const metrics = ((ontology?.certified_metrics as MetricDef[] | undefined) ?? []);
  const views = ((ontology?.views as { name?: string; view_name?: string; description?: string; layer?: string }[] | undefined) ?? []);
  const rules = ((ontology?.domain_rules as { id?: string; rule_id?: string; title?: string; sql_guidance?: string; rule?: string; description?: string }[] | undefined) ?? []);

  const runMetric = async (metricId: string) => {
    setBusy(true);
    setError(null);
    try {
      const res = (await api.kbMetric(metricId, scope, 200)) as unknown as SqlResult;
      setResult(res);
      if (res.executed_sql || res.sql) setSqlText(String(res.executed_sql ?? res.sql));
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  const runSql = async () => {
    setBusy(true);
    setError(null);
    try {
      const res = (await api.kbSql(sqlText, scope, 200)) as unknown as SqlResult;
      setResult(res);
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  const searchLit = async () => {
    if (litQuery.trim().length < 2) return;
    setBusy(true);
    setError(null);
    try {
      setLitResult(await api.kbLiterature(litQuery.trim(), litColl.trim(), litSource, 15));
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  const downloadCsv = () => {
    if (!result?.columns || !result.rows) return;
    const blob = new Blob([toCsv(result.columns, result.rows)], { type: "text/csv;charset=utf-8" });
    const url = URL.createObjectURL(blob);
    const a = document.createElement("a");
    a.href = url;
    a.download = `${result.metric_id ?? "craftbio_kb_query"}.csv`;
    a.click();
    URL.revokeObjectURL(url);
  };

  return (
    <div className="mx-auto grid max-w-[1360px] gap-6 px-4 py-6" data-testid="kb-sql-page">
      <section className="card">
        <div className="flex flex-wrap items-center justify-between gap-3">
          <div>
            <h1 className="text-xl font-semibold tracking-tight">CraftBio KB v3 · SQL &amp; Literature Explorer</h1>
            <p className="text-sm text-muted">
              Consultas read-only auditadas sobre Layer 0 (PathCraft KG), Layer 1 (repositorios/literatura), Layer 2 (experimentos propios) y fichas ResearchFW.
            </p>
          </div>
          <div className="flex flex-wrap items-center gap-2">
            <label className="text-xs font-medium uppercase tracking-wide text-muted" htmlFor="kb-scope">Privacy scope</label>
            <select id="kb-scope" data-testid="kb-scope" className="field w-auto py-1.5 text-sm" value={scope} onChange={(e) => setScope(e.target.value as "all" | "public_only" | "layer2_only")}>
              <option value="all">All mounted layers (L0 + L1 + L2)</option>
              <option value="public_only">Public only (L0 + L1 · zero-leak)</option>
              <option value="layer2_only">Layer 2 only (Own studies)</option>
            </select>
            {onBack && <button type="button" className="btn-ghost py-1.5" onClick={onBack}>← Back</button>}
          </div>
        </div>
        <div className="mt-4 flex flex-wrap gap-2 border-t border-line pt-3">
          {([
            ["metrics", `Certified Metrics (${metrics.length})`],
            ["sql", "Custom SQL (SELECT / WITH)"],
            ["literature", "ResearchFW Literature Search"],
            ["ontology", "Ontology & Audit Trail"],
          ] as const).map(([id, label]) => (
            <button key={id} data-testid={`kb-tab-${id}`} className={tab === id ? "btn-primary py-1.5" : "btn-ghost py-1.5"} onClick={() => setTab(id)}>
              {label}
            </button>
          ))}
        </div>
        <ErrorBox error={error} />
      </section>

      {tab === "metrics" && (
        <section className="card">
          <h2 className="mb-1 text-base font-semibold">Certified Reusable Metrics</h2>
          <Help>Métricas SQL certificadas en <code>kb_ontology.yaml</code>. Respetan el Privacy Scope seleccionado y registran auditoría sin datos sensibles.</Help>
          <div className="grid gap-3 sm:grid-cols-2 lg:grid-cols-3">
            {metrics.map((m) => (
              <button
                key={m.metric_id}
                data-testid={`metric-${m.metric_id}`}
                disabled={busy}
                onClick={() => void runMetric(m.metric_id)}
                className="rounded-xl border border-line bg-bg/50 p-3.5 text-left transition hover:-translate-y-0.5 hover:border-accent"
              >
                <div className="flex items-center justify-between gap-2">
                  <span className="font-medium text-sm">{m.title}</span>
                  <span className="chip text-[11px]">{m.category}</span>
                </div>
                <p className="mt-1 text-xs text-muted">{m.description}</p>
                <div className="mt-2 font-mono text-[11px] text-accent">{m.metric_id}</div>
              </button>
            ))}
          </div>
        </section>
      )}

      {tab === "sql" && (
        <section className="card">
          <h2 className="mb-1 text-base font-semibold">Hardened Read-Only SQL (SELECT / WITH)</h2>
          <div className="mb-2 flex flex-wrap gap-2">
            {SAMPLE_QUERIES.map((sq) => (
              <button key={sq.label} type="button" className="btn-ghost py-1 text-xs" onClick={() => setSqlText(sq.sql)}>
                {sq.label}
              </button>
            ))}
          </div>
          <textarea
            data-testid="kb-sql-input"
            className="field min-h-28 font-mono text-xs"
            value={sqlText}
            onChange={(e) => setSqlText(e.target.value)}
          />
          <div className="mt-3 flex items-center gap-2">
            <button data-testid="kb-sql-run" className="btn-primary py-1.5" disabled={busy || !sqlText.trim()} onClick={() => void runSql()}>
              {busy ? "Running…" : "Execute SELECT"}
            </button>
            <span className="text-xs text-muted">Limit 200 rows · SQLite read-only · scope: <b>{scope}</b></span>
          </div>
        </section>
      )}

      {(tab === "metrics" || tab === "sql") && result && (
        <section className="card" data-testid="kb-sql-result">
          <div className="mb-3 flex flex-wrap items-center gap-2 text-sm">
            <span className="font-semibold">{result.metric_id ?? "SQL Result"}</span>
            <span className="chip">{result.rows?.length ?? 0} rows</span>
            {result.elapsed_ms != null && <span className="chip">{result.elapsed_ms} ms</span>}
            <span className="chip border-ok/40 text-ok">scope: {result.privacy_audit?.scope ?? result.privacy_scope ?? scope}</span>
            {result.privacy_audit?.attached_overlays && (
              <span className="chip">{result.privacy_audit.attached_overlays.filter((o) => o.attached).length} overlays attached</span>
            )}
            {result.columns && result.rows && (
              <button type="button" className="btn-ghost ml-auto py-1 text-xs" onClick={downloadCsv}>Download CSV</button>
            )}
          </div>
          {(result.warnings ?? []).map((w, i) => (
            <p key={i} className="mb-2 text-sm text-warn">⚠ {w}</p>
          ))}
          {(result.scientific_warnings ?? []).map((w, i) => (
            <p key={`sw-${i}`} className="mb-2 text-xs text-warn">
              ⚠ <b>{w.rule_id ?? "Rule"}:</b> {w.message} {w.recommendation ? `(${w.recommendation})` : ""}
            </p>
          ))}
          {(result.executed_sql || result.sql_executed || result.sql) && (
            <details className="mb-3">
              <summary className="cursor-pointer text-xs font-medium text-muted">SQL Executed</summary>
              <pre className="mt-1 overflow-auto rounded-lg bg-elevated p-2.5 text-xs">{String(result.executed_sql ?? result.sql_executed ?? result.sql)}</pre>
            </details>
          )}
          {result.columns && result.rows ? (
            <div className="max-h-[460px] overflow-auto">
              <table className="w-full text-xs">
                <thead className="sticky top-0 bg-surface text-left text-muted">
                  <tr>{result.columns.map((c) => <th key={c} className="px-2 py-1.5">{c}</th>)}</tr>
                </thead>
                <tbody>
                  {result.rows.map((row, ri) => (
                    <tr key={ri} className="border-t border-line">
                      {rowToCells(result.columns ?? [], row).map((cell, ci) => (
                        <td key={ci} className="max-w-xs truncate px-2 py-1" title={cell == null ? "" : String(cell)}>
                          {cell == null ? "—" : typeof cell === "number" ? Number(cell.toPrecision(5)) : String(cell)}
                        </td>
                      ))}
                    </tr>
                  ))}
                </tbody>
              </table>
            </div>
          ) : (
            <pre className="max-h-96 overflow-auto rounded-lg bg-elevated p-3 text-xs">{JSON.stringify(result, null, 2)}</pre>
          )}
        </section>
      )}

      {tab === "literature" && (
        <section className="card">
          <h2 className="mb-1 text-base font-semibold">ResearchFW Semantic Literature Search</h2>
          <Help>Busca en solo lectura sobre <code>indice.sqlite</code> y <code>_fichas.sqlite</code> (artículos y fichas indexadas de tu biblioteca ResearchFW).</Help>
          <div className="flex flex-wrap items-end gap-3">
            <div className="min-w-72 flex-1">
              <label className="label" htmlFor="lit-q">Query (ES / EN)</label>
              <input
                id="lit-q"
                className="field"
                placeholder="SOCS1 STAT3 albuminuria / lipidomics ischemia / renal fibrosis"
                value={litQuery}
                onChange={(e) => setLitQuery(e.target.value)}
                onKeyDown={(e) => { if (e.key === "Enter") void searchLit(); }}
              />
            </div>
            <div>
              <label className="label" htmlFor="lit-coll">Collection (optional)</label>
              <input id="lit-coll" className="field w-40" placeholder="propios, MiS1…" value={litColl} onChange={(e) => setLitColl(e.target.value)} />
            </div>
            <div>
              <label className="label" htmlFor="lit-src">Source</label>
              <select id="lit-src" className="field w-32" value={litSource} onChange={(e) => setLitSource(e.target.value)}>
                <option value="">All</option>
                <option value="ficha">Ficha</option>
                <option value="pdf">PDF</option>
              </select>
            </div>
            <button className="btn-primary" disabled={busy || litQuery.trim().length < 2} onClick={() => void searchLit()}>
              {busy ? "Searching…" : "Search"}
            </button>
          </div>
          {litResult && (
            <pre className="mt-4 max-h-[520px] overflow-auto rounded-xl bg-elevated p-3 text-xs">{JSON.stringify(litResult, null, 2)}</pre>
          )}
        </section>
      )}

      {tab === "ontology" && (
        <div className="grid gap-6 lg:grid-cols-2">
          <section className="card">
            <h2 className="mb-2 text-base font-semibold">Semantic Views &amp; Scientific Rules</h2>
            <div className="grid gap-2 text-xs">
              {views.map((v, idx) => (
                <div key={v.view_name ?? v.name ?? idx} className="rounded-lg border border-line p-2.5">
                  <div className="font-mono font-semibold text-accent">{v.view_name ?? v.name}</div>
                  {v.description && <p className="mt-0.5 text-muted">{v.description}</p>}
                </div>
              ))}
              {rules.length > 0 && (
                <div className="mt-2">
                  <div className="label">Domain SQL Rules</div>
                  {rules.map((r, i) => (
                    <p key={i} className="py-1 text-muted">• <b>{r.title ?? r.rule_id ?? r.id ?? "Rule"}:</b> {r.sql_guidance ?? r.description ?? r.rule ?? JSON.stringify(r)}</p>
                  ))}
                </div>
              )}
            </div>
          </section>
          <section className="card">
            <div className="mb-2 flex items-center justify-between">
              <h2 className="text-base font-semibold">Recent SQL Audit Log</h2>
              <button type="button" className="btn-ghost py-1 text-xs" onClick={() => void api.kbAudit(20).then(setAudit)}>Refresh</button>
            </div>
            <pre className="max-h-[480px] overflow-auto rounded-xl bg-elevated p-3 text-xs">{JSON.stringify(audit ?? { entries: [] }, null, 2)}</pre>
          </section>
        </div>
      )}
    </div>
  );
}
