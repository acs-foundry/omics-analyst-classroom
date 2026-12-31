import { useEffect, useMemo, useState } from "react";
import { api, followJob, type JsonSchema, type ModuleInfo, type ResultTable, type Summary } from "../api";
import { ErrorBox, Help } from "./ErrorBox";
import { ImageOptions } from "./ImageOptions";

interface ManifestStep {
  id: string;
  outputs: Record<string, { file: string }>;
  figures?: Record<string, string[]>;
  artifacts?: Record<string, string>;
  warnings?: string[];
}

function defaultForSchema(prop: JsonSchema, summary: Summary | null, key: string): unknown {
  if (key === "input_file" && summary?.inputs?.length) return summary.inputs[0];
  if (prop.default !== undefined) return prop.default;
  if (prop.enum?.length) return prop.enum[0];
  if (prop.type === "boolean") return false;
  if (prop.type === "integer" || prop.type === "number") return prop.minimum ?? 0;
  if (prop.type === "array") return [];
  return "";
}

// Página de análisis 100% guiada por JSON Schema (module.yaml v2): permite añadir módulos R o Python
// nuevos (o plugins en $CRAFT_DATA_DIR/analyst-modules/) sin tocar TypeScript ni recompilar el frontend.
export function SchemaAnalysisPage({
  mod,
  project,
  onDone,
}: {
  mod: ModuleInfo;
  project: string;
  onDone?: () => void;
}) {
  const [summary, setSummary] = useState<Summary | null>(null);
  const [values, setValues] = useState<Record<string, unknown>>({});
  const [busy, setBusy] = useState(false);
  const [runId, setRunId] = useState<string | null>(null);
  const [outputs, setOutputs] = useState<Record<string, ResultTable>>({});
  const [outputFiles, setOutputFiles] = useState<Record<string, string>>({});
  const [activeTab, setActiveTab] = useState("");
  const [figures, setFigures] = useState<string[]>([]);
  const [artifacts, setArtifacts] = useState<Record<string, string>>({});
  const [zoomImg, setZoomImg] = useState<string | null>(null);
  const [warnings, setWarnings] = useState<string[]>([]);
  const [error, setError] = useState<string | null>(null);
  const [kbSaved, setKbSaved] = useState<string | null>(null);

  const props = useMemo(() => mod.params?.properties ?? {}, [mod]);
  const propKeys = useMemo(() => Object.keys(props).filter((k) => k !== "block" && k !== "exclude_groups"), [props]);

  useEffect(() => {
    api.summary(project).then((s) => {
      setSummary(s);
      const init: Record<string, unknown> = {};
      for (const k of propKeys) {
        init[k] = defaultForSchema(props[k], s, k);
      }
      setValues(init);
    }).catch((e) => setError((e as Error).message));
  }, [project, mod.id, propKeys, props]);

  const setVal = (k: string, v: unknown) => setValues((cur) => ({ ...cur, [k]: v }));

  const submit = async () => {
    if (!summary) return;
    setBusy(true);
    setError(null);
    try {
      const cleaned: Record<string, unknown> = {};
      for (const k of propKeys) {
        const schema = props[k];
        const raw = values[k];
        if (schema.type === "array") {
          cleaned[k] = Array.isArray(raw)
            ? raw
            : String(raw ?? "")
                .split(",")
                .map((x) => x.trim())
                .filter(Boolean);
        } else if (schema.type === "integer") {
          cleaned[k] = Number.isFinite(Number(raw)) ? Math.round(Number(raw)) : schema.default ?? 0;
        } else if (schema.type === "number") {
          cleaned[k] = Number.isFinite(Number(raw)) ? Number(raw) : schema.default ?? 0;
        } else if (schema.type === "boolean") {
          cleaned[k] = Boolean(raw);
        } else {
          cleaned[k] = String(raw ?? "");
        }
      }
      const needsBlock = Boolean(props.block) && !mod.ui?.omit_block && summary.blocks.length > 0;
      const params = needsBlock ? { block: summary.blocks[0].name, ...cleaned } : cleaned;
      const stepId = mod.id.replace(/[^A-Za-z0-9_]/g, "_");
      const run = await followJob((await api.upsertStep(project, stepId, mod.id, params)).job);
      const man = (await api.manifest(project, run)) as unknown as { steps: ManifestStep[] };
      const st = man.steps.find((s) => s.id === stepId);
      if (!st) throw new Error(`Paso ${stepId} no encontrado en manifest.`);
      const loaded: Record<string, ResultTable> = {};
      const files: Record<string, string> = {};
      for (const [k, meta] of Object.entries(st.outputs ?? {})) {
        const fname = meta.file.replace(/^results\//, "");
        files[k] = fname;
        loaded[k] = await api.result(project, run, fname, 5000);
      }
      setOutputFiles(files);
      setOutputs(loaded);
      const preferred = mod.ui?.result && loaded[mod.ui.result] ? mod.ui.result : Object.keys(loaded)[0] ?? "";
      setActiveTab(preferred);
      setFigures(Object.values(st.figures ?? {}).flat().map((x) => x.replace(/^figures\//, "")));
      setArtifacts(st.artifacts ?? {});
      setWarnings(([] as string[]).concat(st.warnings ?? []));
      setRunId(run);
      setKbSaved(null);
      onDone?.();
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  const svgs = figures.filter((f) => f.endsWith(".svg"));
  const qcOverlays = figures.filter((f) => f.includes("__qc_") && f.endsWith(".png"));
  const activeTable = activeTab ? outputs[activeTab] : null;
  const summaryTable = mod.ui?.summary && outputs[mod.ui.summary] ? outputs[mod.ui.summary] : null;
  const firstFigName = svgs[0]?.split("__")[1]?.replace(/\.svg$/, "") ?? mod.ui?.figure ?? "";

  return (
    <div className="grid gap-6" data-testid={`schema-page-${mod.id}`}>
      <section className="card">
        <div className="mb-1 flex flex-wrap items-center gap-2">
          <h2 className="text-lg font-semibold">{mod.title}</h2>
          <span className="chip text-[11px] uppercase">{mod.runtime ?? "r"}</span>
          {mod.validation?.status === "validated" ? (
            <span
              data-testid="module-validation-badge"
              className="chip border-ok/50 text-[11px] text-ok"
              title={mod.validation?.report ? `Validado: ${mod.validation.report}` : "Validado numéricamente"}
            >
              validated
            </span>
          ) : mod.validation?.status === "experimental" ? (
            <span
              data-testid="module-validation-badge"
              className="chip border-warn/50 bg-warn/10 text-[11px] text-warn"
              title="Módulo experimental: pendiente de contraste numérico contra referencia (DEC-42f5f3e9)"
            >
              experimental
            </span>
          ) : null}
          {mod.lifecycle && mod.lifecycle !== "active" && (
            <span className="chip border-warn/50 text-[11px] text-warn">{mod.lifecycle}</span>
          )}
          {mod.source === "local" && <span className="chip border-accent/50 text-[11px] text-accent">local plugin</span>}
          {mod.version && <span className="text-xs text-muted">v{mod.version}</span>}
        </div>
        {mod.ui?.help && <Help>{mod.ui.help}</Help>}
        {mod.lifecycle === "deprecated" && (
          <p className="mb-3 rounded-lg border border-warn/40 bg-warn/10 px-3 py-2 text-xs text-warn">
            Módulo obsoleto (conservado por reproducibilidad histórica){mod.replaced_by ? ` — sustituye por: ${mod.replaced_by}` : ""}.
          </p>
        )}

        <div className="grid gap-3 sm:grid-cols-2 lg:grid-cols-3">
          {propKeys.map((k) => {
            const p = props[k];
            const label = p.description || k.replace(/_/g, " ");
            const val = values[k];
            if (p.type === "boolean") {
              return (
                <label key={k} className="flex items-center gap-2 self-end pb-2 text-sm">
                  <input type="checkbox" data-testid={`sf-${k}`} checked={Boolean(val)} onChange={(e) => setVal(k, e.target.checked)} />
                  <span>{label}</span>
                </label>
              );
            }
            if (p.enum?.length) {
              return (
                <div key={k}>
                  <label className="label" htmlFor={`sf-${k}`}>{label}</label>
                  <select id={`sf-${k}`} data-testid={`sf-${k}`} className="field py-1.5" value={String(val ?? p.enum[0])} onChange={(e) => setVal(k, e.target.value)}>
                    {p.enum.map((opt) => <option key={opt} value={opt}>{opt}</option>)}
                  </select>
                </div>
              );
            }
            if (k === "input_file" && summary?.inputs?.length) {
              return (
                <div key={k}>
                  <label className="label" htmlFor={`sf-${k}`}>{label}</label>
                  <select id={`sf-${k}`} data-testid={`sf-${k}`} className="field py-1.5" value={String(val ?? "")} onChange={(e) => setVal(k, e.target.value)}>
                    <option value="">(auto / latest input)</option>
                    {summary.inputs.map((f) => <option key={f} value={f}>{f}</option>)}
                  </select>
                </div>
              );
            }
            if (p.type === "integer" || p.type === "number") {
              return (
                <div key={k}>
                  <label className="label" htmlFor={`sf-${k}`}>{label}</label>
                  <input
                    id={`sf-${k}`}
                    data-testid={`sf-${k}`}
                    type="number"
                    className="field py-1.5"
                    step={p.type === "integer" ? 1 : "any"}
                    min={p.minimum}
                    max={p.maximum}
                    value={val === "" || val === undefined ? "" : Number(val)}
                    onChange={(e) => setVal(k, e.target.value === "" ? "" : Number(e.target.value))}
                  />
                </div>
              );
            }
            return (
              <div key={k}>
                <label className="label" htmlFor={`sf-${k}`}>{label}</label>
                <input
                  id={`sf-${k}`}
                  data-testid={`sf-${k}`}
                  className="field py-1.5"
                  placeholder={p.type === "array" ? "comma-separated values" : ""}
                  value={Array.isArray(val) ? val.join(", ") : String(val ?? "")}
                  onChange={(e) => setVal(k, e.target.value)}
                />
              </div>
            );
          })}
        </div>

        <div className="mt-4 flex flex-wrap items-center gap-3">
          <button data-testid="submit-schema-analysis" className="btn-primary" disabled={busy || !summary} onClick={submit}>
            {busy ? "Running…" : "Submit"}
          </button>
          {mod.citations && mod.citations.length > 0 && (
            <span className="text-xs text-muted">Ref: {mod.citations.join(" · ")}</span>
          )}
        </div>
        <ErrorBox error={error} />
        {warnings.map((w, i) => <p key={i} className="mt-2 text-sm text-warn">⚠ {w}</p>)}
      </section>

      {runId && (
        <>
          {(summaryTable?.rows[0] || svgs.length > 0) && (
            <section className="card">
              {summaryTable?.rows[0] && (
                <div className="mb-3 flex flex-wrap gap-2 text-sm" data-testid="schema-metrics">
                  {summaryTable.columns.map((c, i) => {
                    const v = summaryTable.rows[0][i];
                    return (
                      <span key={c} className="chip">
                        {c}: <b className="ml-1">{typeof v === "number" ? (Number.isInteger(v) ? v : Number(v.toPrecision(4))) : String(v ?? "—")}</b>
                      </span>
                    );
                  })}
                </div>
              )}
              {svgs.length > 0 && (
                <div className="grid gap-4" data-testid="schema-figures">
                  {svgs.map((f) => (
                    <img key={f} className="mx-auto max-h-[640px] rounded-xl bg-white p-2" src={api.figureUrl(project, runId, f)} alt={f} />
                  ))}
                </div>
              )}
              {qcOverlays.length > 0 && (
                <div className="mt-4" data-testid="qc-overlay-gallery">
                  <div className="label mb-2">Blinded QC Overlays (clic para ampliar)</div>
                  <div className="grid gap-3 md:grid-cols-2">
                    {qcOverlays.map((f) => {
                      const url = api.figureUrl(project, runId, f);
                      return (
                        <button
                          key={f}
                          type="button"
                          onClick={() => setZoomImg(url)}
                          className="overflow-hidden rounded-xl border border-line bg-bg/60 p-2 text-left transition hover:border-accent"
                        >
                          <img className="w-full rounded-lg bg-white" src={url} alt={f} />
                          <div className="mt-1.5 truncate font-mono text-[11px] text-muted">{f.split("__").pop()}</div>
                        </button>
                      );
                    })}
                  </div>
                </div>
              )}
              <div className="mt-3 flex flex-wrap gap-2 text-sm">
                {figures.filter((f) => !f.endsWith(".json")).map((f) => (
                  <a key={f} className="btn-ghost py-1 text-xs" href={api.figureUrl(project, runId, f)} download>
                    {f.split("__").pop()}
                  </a>
                ))}
                {Object.entries(artifacts).map(([label, rel]) => {
                  const fname = rel.replace(/^artifacts\//, "");
                  return (
                    <a
                      key={label}
                      className="btn-ghost border-accent/40 py-1 text-xs text-accent"
                      href={`/api/projects/${project}/runs/${runId}/artifacts/${fname}`}
                      download
                    >
                      ⬇ {label}
                    </a>
                  );
                })}
                {firstFigName && <ImageOptions project={project} runId={runId} step={mod.id} figure={firstFigName} />}
                {mod.ui?.kb_commit && (
                  <button
                    type="button"
                    data-testid="commit-lab-kb"
                    className="btn-ghost border-ok/40 py-1 text-xs text-ok"
                    onClick={async () => {
                      setError(null);
                      try {
                        const res = await api.commitLabKb(project, runId, {
                          step: mod.id.replace(/[^A-Za-z0-9_]/g, "_"),
                          study_id: `${project}_${mod.id}`,
                          title: `${project} · ${mod.title}`,
                          notes: "Committed from Lab Analyst (preserves active & negative results)",
                        });
                        setKbSaved(res.path);
                      } catch (e) {
                        setError((e as Error).message);
                      }
                    }}
                  >
                    Prepare for CraftBio KB (capsule staging)
                  </button>
                )}
              </div>
              {kbSaved && <p className="mt-2 text-xs text-ok">✓ Staged in the capsule (promotion to the common KB requires fw and SM confirmation): <code>{kbSaved}</code></p>}
            </section>
          )}

          {Object.keys(outputs).length > 0 && (
            <section className="card">
              <div className="mb-3 flex flex-wrap items-center gap-2">
                {Object.keys(outputs).map((k) => (
                  <button
                    key={k}
                    type="button"
                    className={activeTab === k ? "btn-primary py-1 text-xs" : "btn-ghost py-1 text-xs"}
                    onClick={() => setActiveTab(k)}
                  >
                    {k} ({outputs[k].n})
                  </button>
                ))}
                {activeTab && outputFiles[activeTab] && (
                  <a className="btn-ghost ml-auto py-1 text-xs" href={api.csvUrl(project, runId, outputFiles[activeTab])} download>
                    Download CSV
                  </a>
                )}
              </div>
              {activeTable && (
                <div className="max-h-[460px] overflow-auto">
                  <table className="w-full text-xs" data-testid="schema-table">
                    <thead className="sticky top-0 bg-surface text-left text-muted">
                      <tr>{activeTable.columns.map((c) => <th key={c} className="px-2 py-1.5">{c}</th>)}</tr>
                    </thead>
                    <tbody>
                      {activeTable.rows.slice(0, 300).map((r, ri) => (
                        <tr key={ri} className="border-t border-line hover:bg-elevated">
                          {r.map((cell, ci) => (
                            <td key={ci} className="max-w-xs truncate px-2 py-1" title={cell == null ? "" : String(cell)}>
                              {cell == null ? "—" : typeof cell === "number" ? (Math.abs(cell) < 1e-3 && cell !== 0 ? cell.toExponential(2) : Number(cell.toPrecision(5))) : String(cell)}
                            </td>
                          ))}
                        </tr>
                      ))}
                    </tbody>
                  </table>
                </div>
              )}
            </section>
          )}
        </>
      )}
      {zoomImg && (
        <div
          className="fixed inset-0 z-50 flex items-center justify-center bg-black/75 p-4 backdrop-blur-xs"
          onClick={() => setZoomImg(null)}
        >
          <img className="max-h-[92vh] max-w-[94vw] rounded-2xl bg-white p-2 shadow-2xl" src={zoomImg} alt="QC Overlay Zoom" />
        </div>
      )}
    </div>
  );
}
