import { useCallback, useEffect, useState } from "react";
import {
  api,
  type GeneratedDossier,
  type HubCampaign,
  type HubStateResponse,
  type KbMetaReport,
} from "../api";
import { ErrorBox, Help } from "../components/ErrorBox";
import { MicroscopeIcon } from "../components/MicroscopeIcon";

type HubTab = "campaigns" | "meta" | "suite";

export function CraftbioHubPage({ onNavigate }: { onNavigate: (tab: "oa" | "la" | "ma" | "kb") => void }) {
  const [tab, setTab] = useState<HubTab>("campaigns");
  const [hub, setHub] = useState<HubStateResponse | null>(null);
  const [selectedId, setSelectedId] = useState<string>("");
  const [error, setError] = useState<string | null>(null);
  const [notice, setNotice] = useState<string | null>(null);
  const [busy, setBusy] = useState(false);

  // New campaign form
  const [campId, setCampId] = useState("");
  const [campTitle, setCampTitle] = useState("");
  const [campDisease, setCampDisease] = useState("");
  const [campSpecies, setCampSpecies] = useState("mouse + human");

  // New hypothesis form
  const [hypText, setHypText] = useState("");
  const [hypStatus, setHypStatus] = useState("proposed");
  const [hypTargets, setHypTargets] = useState("");
  const [hypEvidence, setHypEvidence] = useState("");

  // New DMTA cycle form
  const [dmtaCandidate, setDmtaCandidate] = useState("");
  const [dmtaModality, setDmtaModality] = useState("peptide");
  const [dmtaTool, setDmtaTool] = useState("GeneCraft");
  const [dmtaMetric, setDmtaMetric] = useState("IC50_uM");
  const [dmtaPred, setDmtaPred] = useState("");
  const [dmtaMeas, setDmtaMeas] = useState("");
  const [dmtaOutcome, setDmtaOutcome] = useState("testing");
  const [dmtaRef, setDmtaRef] = useState("");
  const [dmtaNotes, setDmtaNotes] = useState("");

  // Dossier preview
  const [dossier, setDossier] = useState<GeneratedDossier | null>(null);

  // Meta-analysis state
  const [metaScope, setMetaScope] = useState<"all" | "public_only" | "layer2_only">("all");
  const [minStudies, setMinStudies] = useState(2);
  const [metaFilter, setMetaFilter] = useState("");
  const [metaReport, setMetaReport] = useState<KbMetaReport | null>(null);

  const loadHub = useCallback(async () => {
    try {
      const st = await api.hubState();
      setHub(st);
      setSelectedId((cur) => (cur && st.campaigns.some((c) => c.id === cur) ? cur : st.campaigns[0]?.id ?? ""));
    } catch (e) {
      setError((e as Error).message);
    }
  }, []);

  useEffect(() => {
    void loadHub();
  }, [loadHub]);

  const activeCamp: HubCampaign | null = hub?.campaigns.find((c) => c.id === selectedId) ?? null;

  const createCampaign = async () => {
    if (!campId.trim() || !campTitle.trim()) return;
    setBusy(true);
    setError(null);
    setNotice(null);
    try {
      await api.hubCreateCampaign({
        id: campId.trim(),
        title: campTitle.trim(),
        disease: campDisease.trim(),
        species: campSpecies.trim(),
        status: "active",
      });
      const createdId = campId.trim();
      setCampId("");
      setCampTitle("");
      setCampDisease("");
      await loadHub();
      setSelectedId(createdId);
      setNotice(`Campaign '${createdId}' saved.`);
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  const addHypothesis = async () => {
    if (!activeCamp || !hypText.trim()) return;
    setBusy(true);
    setError(null);
    try {
      await api.hubAddHypothesis({
        campaign: activeCamp.id,
        statement: hypText.trim(),
        status: hypStatus,
        targets: hypTargets,
        evidence: hypEvidence,
      });
      setHypText("");
      setHypTargets("");
      setHypEvidence("");
      await loadHub();
      setNotice("Hypothesis recorded.");
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  const logDmta = async () => {
    if (!activeCamp || !dmtaCandidate.trim()) return;
    setBusy(true);
    setError(null);
    try {
      await api.hubLogDmta({
        campaign: activeCamp.id,
        candidate: dmtaCandidate.trim(),
        modality: dmtaModality,
        tool: dmtaTool,
        metric: dmtaMetric,
        predicted: dmtaPred.trim() === "" ? null : Number(dmtaPred),
        measured: dmtaMeas.trim() === "" ? null : Number(dmtaMeas),
        outcome: dmtaOutcome,
        run_ref: dmtaRef.trim(),
        notes: dmtaNotes.trim(),
      });
      setDmtaCandidate("");
      setDmtaPred("");
      setDmtaMeas("");
      setDmtaRef("");
      setDmtaNotes("");
      await loadHub();
      setNotice("DMTA iteration recorded.");
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  const buildDossier = async () => {
    if (!activeCamp) return;
    setBusy(true);
    setError(null);
    try {
      const d = await api.hubDossier(activeCamp.id, metaScope);
      setDossier(d);
      setNotice(`Translational Dossier written to ${d.md_path}`);
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  const runMeta = async () => {
    setBusy(true);
    setError(null);
    try {
      const r = await api.hubMeta({ scope: metaScope, min_studies: minStudies, filter: metaFilter, limit: 150 });
      setMetaReport(r);
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  const launchDesktop = async (appId: string) => {
    setError(null);
    setNotice(null);
    try {
      const res = await api.hubLaunch(appId);
      setNotice(`Launched ${res.label} locally.`);
    } catch (e) {
      setError((e as Error).message);
    }
  };

  return (
    <div className="mx-auto grid max-w-[1360px] gap-6 px-4 py-6" data-testid="craftbio-hub-page">
      <section className="hero-card">
        <div className="flex flex-wrap items-start justify-between gap-4">
          <div className="flex items-center gap-3.5">
            <MicroscopeIcon suite="hub" size={48} />
            <div>
              <h1 className="text-2xl font-semibold tracking-tight">CraftBio Hub · Suite v3</h1>
              <p className="mt-1 text-sm text-muted">
                Libro de campañas traslacionales, ciclos DMTA (incluyendo resultados negativos), meta-análisis KB v3 (DerSimonian-Laird) y lanzador de la suite.
              </p>
            </div>
          </div>
          <div className="flex flex-wrap gap-2 text-xs">
            <span className="chip">{hub?.campaigns.length ?? 0} campaigns</span>
            <span className="chip">{hub?.mounted_kb_packs ?? 0} KB packs</span>
            <span className="chip">{hub?.mounted_studies ?? 0} studies</span>
            <span className="chip">{hub?.registered_tools?.length ?? 0} registered tools</span>
          </div>
        </div>

        <div className="mt-4 flex flex-wrap gap-2 border-t border-line pt-3">
          {([
            ["campaigns", "Campaigns, Hypotheses & DMTA"],
            ["meta", "KB v3 Meta-Analysis & Contradictions"],
            ["suite", "Analyst Family & Desktop Launcher"],
          ] as const).map(([id, label]) => (
            <button
              key={id}
              type="button"
              data-testid={`hub-tab-${id}`}
              className={tab === id ? "btn-primary py-1.5" : "btn-ghost py-1.5"}
              onClick={() => setTab(id)}
            >
              {label}
            </button>
          ))}
        </div>
        <ErrorBox error={error} />
        {notice && <p className="mt-2 text-xs text-ok">✓ {notice}</p>}
      </section>

      {tab === "campaigns" && (
        <div className="grid gap-6 lg:grid-cols-[320px_1fr]">
          <aside className="grid content-start gap-4">
            <section className="card">
              <h2 className="mb-2 text-sm font-semibold">Campaigns</h2>
              <div className="grid gap-2">
                {(hub?.campaigns ?? []).length === 0 && (
                  <p className="text-xs text-muted">No campaigns yet. Create your first translational campaign below.</p>
                )}
                {(hub?.campaigns ?? []).map((c) => (
                  <button
                    key={c.id}
                    type="button"
                    data-testid={`campaign-item-${c.id}`}
                    onClick={() => {
                      setSelectedId(c.id);
                      setDossier(null);
                    }}
                    className={`rounded-xl border p-3 text-left transition ${
                      selectedId === c.id ? "border-accent bg-accent/10" : "border-line hover:border-accent/60"
                    }`}
                  >
                    <div className="flex items-center justify-between gap-2">
                      <span className="font-mono text-xs font-semibold text-accent">{c.id}</span>
                      <span className="chip text-[10px]">{c.status}</span>
                    </div>
                    <div className="mt-0.5 text-sm font-medium">{c.title}</div>
                    <div className="mt-1 text-[11px] text-muted">
                      {c.disease || "—"} · {c.hypotheses.length} hyp · {c.dmta_cycles.length} DMTA
                    </div>
                  </button>
                ))}
              </div>
            </section>

            <section className="card">
              <h2 className="mb-2 text-sm font-semibold">New Campaign</h2>
              <div className="grid gap-2.5 text-xs">
                <input
                  data-testid="hub-new-camp-id"
                  className="field py-1.5"
                  placeholder="ID (e.g. MIS1-DKD)"
                  value={campId}
                  onChange={(e) => setCampId(e.target.value)}
                />
                <input
                  data-testid="hub-new-camp-title"
                  className="field py-1.5"
                  placeholder="Title (e.g. MiS1 Renal Fibrosis)"
                  value={campTitle}
                  onChange={(e) => setCampTitle(e.target.value)}
                />
                <input
                  className="field py-1.5"
                  placeholder="Disease / Context (e.g. DKD)"
                  value={campDisease}
                  onChange={(e) => setCampDisease(e.target.value)}
                />
                <input
                  className="field py-1.5"
                  placeholder="Species (e.g. mouse + human)"
                  value={campSpecies}
                  onChange={(e) => setCampSpecies(e.target.value)}
                />
                <button
                  type="button"
                  data-testid="hub-create-camp-btn"
                  className="btn-primary py-1.5"
                  disabled={busy || !campId.trim() || !campTitle.trim()}
                  onClick={() => void createCampaign()}
                >
                  Save Campaign
                </button>
              </div>
            </section>
          </aside>

          <div className="grid content-start gap-6">
            {!activeCamp ? (
              <section className="card text-sm text-muted">
                Select or create a campaign on the left to manage hypotheses, DMTA cycles, negative results, and Translational Dossiers.
              </section>
            ) : (
              <>
                <section className="card">
                  <div className="flex flex-wrap items-center justify-between gap-3">
                    <div>
                      <span className="font-mono text-xs text-accent">{activeCamp.id}</span>
                      <h2 className="text-lg font-semibold">{activeCamp.title}</h2>
                      <p className="text-xs text-muted">
                        Disease: {activeCamp.disease || "—"} · Species: {activeCamp.species || "—"} · Status: <b>{activeCamp.status}</b>
                      </p>
                    </div>
                    <button
                      type="button"
                      data-testid="hub-generate-dossier"
                      className="btn-primary py-1.5 text-sm"
                      disabled={busy}
                      onClick={() => void buildDossier()}
                    >
                      Generate Translational Dossier (MD + JSON)
                    </button>
                  </div>
                </section>

                <section className="card">
                  <h3 className="mb-2 text-base font-semibold">1. Hypotheses &amp; Analyst/KB Evidence Links</h3>
                  {activeCamp.hypotheses.length > 0 && (
                    <div className="mb-4 grid gap-2">
                      {activeCamp.hypotheses.map((h) => (
                        <div key={h.id} className="rounded-lg border border-line p-3 text-xs">
                          <div className="flex flex-wrap items-center gap-2">
                            <span className="font-mono font-semibold text-accent">{h.id}</span>
                            <span className={`chip text-[11px] ${h.status === "refuted" ? "border-warn/60 text-warn" : h.status === "supported" ? "border-ok/60 text-ok" : ""}`}>
                              {h.status}
                            </span>
                            {h.target_symbols.map((t) => <span key={t} className="chip text-[11px]">{t}</span>)}
                          </div>
                          <p className="mt-1 text-sm">{h.statement}</p>
                          {h.evidence_refs.length > 0 && (
                            <p className="mt-1 text-muted">Evidence: {h.evidence_refs.join(" · ")}</p>
                          )}
                        </div>
                      ))}
                    </div>
                  )}
                  <div className="grid gap-2.5 sm:grid-cols-2 lg:grid-cols-4">
                    <input
                      className="field py-1.5 sm:col-span-2"
                      placeholder="Falsifiable hypothesis statement…"
                      value={hypText}
                      onChange={(e) => setHypText(e.target.value)}
                    />
                    <select className="field py-1.5" value={hypStatus} onChange={(e) => setHypStatus(e.target.value)}>
                      <option value="proposed">proposed</option>
                      <option value="testing">testing</option>
                      <option value="supported">supported</option>
                      <option value="refuted">refuted</option>
                      <option value="inconclusive">inconclusive</option>
                    </select>
                    <input
                      className="field py-1.5"
                      placeholder="Targets (STAT3, SOCS1)"
                      value={hypTargets}
                      onChange={(e) => setHypTargets(e.target.value)}
                    />
                    <input
                      className="field py-1.5 sm:col-span-3"
                      placeholder="Evidence refs (oa:run_001, la:ic50_002, ma:cox_003)"
                      value={hypEvidence}
                      onChange={(e) => setHypEvidence(e.target.value)}
                    />
                    <button type="button" className="btn-ghost py-1.5" disabled={busy || !hypText.trim()} onClick={() => void addHypothesis()}>
                      + Add Hypothesis
                    </button>
                  </div>
                </section>

                <section className="card">
                  <h3 className="mb-1 text-base font-semibold">2. DMTA Cycles (Predicted vs Measured · Negative Results Preserved)</h3>
                  <Help>Registra tanto éxitos como resultados negativos (<code>negative_result</code>, <code>inactive</code>, <code>toxic</code>) para calibrar futuras iteraciones sin sesgo de publicación.</Help>
                  {activeCamp.dmta_cycles.length > 0 && (
                    <div className="mb-4 max-h-72 overflow-auto">
                      <table className="w-full text-xs">
                        <thead className="sticky top-0 bg-surface text-left text-muted">
                          <tr>
                            <th className="px-2 py-1.5">Cycle</th>
                            <th className="px-2 py-1.5">Candidate</th>
                            <th className="px-2 py-1.5">Tool</th>
                            <th className="px-2 py-1.5">Metric</th>
                            <th className="px-2 py-1.5">Pred</th>
                            <th className="px-2 py-1.5">Meas</th>
                            <th className="px-2 py-1.5">Outcome</th>
                            <th className="px-2 py-1.5">Run / Notes</th>
                          </tr>
                        </thead>
                        <tbody>
                          {activeCamp.dmta_cycles.map((d) => {
                            const isNeg = d.outcome.includes("negative") || d.outcome.includes("fail") || d.outcome.includes("toxic");
                            return (
                              <tr key={d.cycle_id} className="border-t border-line">
                                <td className="px-2 py-1 font-mono">{d.cycle_id}</td>
                                <td className="px-2 py-1 font-medium">{d.candidate_name} <span className="text-muted">({d.modality})</span></td>
                                <td className="px-2 py-1">{d.design_tool}</td>
                                <td className="px-2 py-1">{d.metric}</td>
                                <td className="px-2 py-1">{d.predicted_value ?? "—"}</td>
                                <td className="px-2 py-1">{d.measured_value ?? "—"}</td>
                                <td className="px-2 py-1">
                                  <span className={`chip text-[11px] ${isNeg ? "border-warn/60 text-warn" : "border-ok/60 text-ok"}`}>
                                    {d.outcome}
                                  </span>
                                </td>
                                <td className="max-w-xs truncate px-2 py-1 text-muted" title={d.notes}>
                                  {d.run_ref ? `${d.run_ref} · ` : ""}{d.notes || "—"}
                                </td>
                              </tr>
                            );
                          })}
                        </tbody>
                      </table>
                    </div>
                  )}
                  <div className="grid gap-2.5 sm:grid-cols-2 lg:grid-cols-4">
                    <input className="field py-1.5" placeholder="Candidate name" value={dmtaCandidate} onChange={(e) => setDmtaCandidate(e.target.value)} />
                    <select className="field py-1.5" value={dmtaModality} onChange={(e) => setDmtaModality(e.target.value)}>
                      <option value="small_molecule">small_molecule</option>
                      <option value="peptide">peptide</option>
                      <option value="antibody">antibody</option>
                      <option value="mrna_construct">mrna_construct</option>
                    </select>
                    <input className="field py-1.5" placeholder="Design tool (ChemCraft, GeneCraft…)" value={dmtaTool} onChange={(e) => setDmtaTool(e.target.value)} />
                    <input className="field py-1.5" placeholder="Metric (IC50_uM, KD_nM, AUC…)" value={dmtaMetric} onChange={(e) => setDmtaMetric(e.target.value)} />
                    <input className="field py-1.5" type="number" step="any" placeholder="Predicted value" value={dmtaPred} onChange={(e) => setDmtaPred(e.target.value)} />
                    <input className="field py-1.5" type="number" step="any" placeholder="Measured value (Lab Analyst)" value={dmtaMeas} onChange={(e) => setDmtaMeas(e.target.value)} />
                    <select className="field py-1.5" value={dmtaOutcome} onChange={(e) => setDmtaOutcome(e.target.value)}>
                      <option value="testing">testing</option>
                      <option value="active_hit">active_hit</option>
                      <option value="lead_candidate">lead_candidate</option>
                      <option value="negative_result">negative_result (inactive)</option>
                      <option value="toxic_fail">toxic_fail</option>
                    </select>
                    <input className="field py-1.5" placeholder="Run ref (e.g. la:ic50_004)" value={dmtaRef} onChange={(e) => setDmtaRef(e.target.value)} />
                    <input className="field py-1.5 sm:col-span-3" placeholder="Notes / SAR insight / failure reason" value={dmtaNotes} onChange={(e) => setDmtaNotes(e.target.value)} />
                    <button type="button" className="btn-ghost py-1.5" disabled={busy || !dmtaCandidate.trim()} onClick={() => void logDmta()}>
                      + Log DMTA Cycle
                    </button>
                  </div>
                </section>

                {dossier && (
                  <section className="card" data-testid="hub-dossier-preview">
                    <div className="mb-2 flex flex-wrap items-center gap-2 text-xs">
                      <span className="font-semibold text-sm">Translational Dossier Preview</span>
                      <span className="chip">{dossier.n_hypotheses} hypotheses</span>
                      <span className="chip">{dossier.n_dmta_cycles} DMTA cycles</span>
                      <span className="chip border-warn/40 text-warn">{dossier.n_negative_results} negative results</span>
                      <span className="text-muted ml-auto">Saved: <code>{dossier.md_path}</code></span>
                    </div>
                    <pre className="max-h-96 overflow-auto rounded-xl bg-elevated p-3 text-xs whitespace-pre-wrap">{dossier.markdown_preview}</pre>
                  </section>
                )}
              </>
            )}
          </div>
        </div>
      )}

      {tab === "meta" && (
        <section className="card" data-testid="hub-meta-panel">
          <div className="flex flex-wrap items-end gap-3">
            <div>
              <label className="label" htmlFor="meta-scope">Privacy Scope</label>
              <select id="meta-scope" className="field w-auto py-1.5" value={metaScope} onChange={(e) => setMetaScope(e.target.value as "all" | "public_only" | "layer2_only")}>
                <option value="all">All mounted layers (L0 + L1 + L2)</option>
                <option value="public_only">Public only (L0 + L1)</option>
                <option value="layer2_only">Layer 2 only (Own studies)</option>
              </select>
            </div>
            <div>
              <label className="label" htmlFor="meta-mink">Min Studies (k)</label>
              <input id="meta-mink" type="number" min={2} max={20} className="field w-24 py-1.5" value={minStudies} onChange={(e) => setMinStudies(Math.max(2, Number(e.target.value) || 2))} />
            </div>
            <div className="min-w-48 flex-1">
              <label className="label" htmlFor="meta-filter">Entity Symbol Filter (optional)</label>
              <input id="meta-filter" className="field py-1.5" placeholder="e.g. STAT3, COL1A1, PCS…" value={metaFilter} onChange={(e) => setMetaFilter(e.target.value)} />
            </div>
            <button type="button" data-testid="hub-run-meta" className="btn-primary py-1.5" disabled={busy} onClick={() => void runMeta()}>
              {busy ? "Computing…" : "Run DerSimonian-Laird Meta-Analysis"}
            </button>
          </div>
          <Help>Agrega efectos significativos de <code>kb_molecular_signatures</code> entre estudios (L1 + L2), calcula efecto combinado random-effects, I² y señala contradicciones direccionales entre especies o biofluidos.</Help>

          {metaReport && (
            <div className="mt-4">
              <div className="mb-3 flex flex-wrap gap-2 text-xs">
                <span className="chip">{metaReport.total_entities} multi-study entities</span>
                <span className={`chip ${metaReport.contradiction_count > 0 ? "border-warn/60 text-warn" : "border-ok/60 text-ok"}`}>
                  {metaReport.contradiction_count} directional contradictions
                </span>
                <span className="chip">scope: {metaReport.scope}</span>
              </div>
              {metaReport.entries.length === 0 ? (
                <p className="text-sm text-muted">No entities met k ≥ {metaReport.min_studies} significant studies under the selected filter.</p>
              ) : (
                <div className="max-h-[480px] overflow-auto">
                  <table className="w-full text-xs">
                    <thead className="sticky top-0 bg-surface text-left text-muted">
                      <tr>
                        <th className="px-2 py-1.5">Entity</th>
                        <th className="px-2 py-1.5">k</th>
                        <th className="px-2 py-1.5">Pooled log2FC [95% CI]</th>
                        <th className="px-2 py-1.5">I² %</th>
                        <th className="px-2 py-1.5">Consistency</th>
                        <th className="px-2 py-1.5">Species / Specimens</th>
                        <th className="px-2 py-1.5">Alert</th>
                      </tr>
                    </thead>
                    <tbody>
                      {metaReport.entries.map((e) => (
                        <tr key={e.entity_symbol} className="border-t border-line hover:bg-elevated">
                          <td className="px-2 py-1 font-mono font-semibold">{e.entity_symbol}</td>
                          <td className="px-2 py-1">{e.k_studies} ({e.n_up}↑/{e.n_down}↓)</td>
                          <td className="px-2 py-1">{e.pooled_log2_fc.toFixed(2)} [{e.ci_low.toFixed(2)}, {e.ci_high.toFixed(2)}]</td>
                          <td className="px-2 py-1">{e.i2_pct.toFixed(1)}%</td>
                          <td className="px-2 py-1">{e.consistency_pct.toFixed(0)}%</td>
                          <td className="max-w-xs truncate px-2 py-1 text-muted">{e.species.join(", ")} · {e.specimens.join(", ")}</td>
                          <td className="px-2 py-1">
                            {e.contradiction ? (
                              <span className="chip border-warn/60 text-[11px] text-warn" title={e.contradiction_note}>⚠ Contradiction</span>
                            ) : (
                              <span className="chip border-ok/40 text-[11px] text-ok">Concordant</span>
                            )}
                          </td>
                        </tr>
                      ))}
                    </tbody>
                  </table>
                </div>
              )}
            </div>
          )}
        </section>
      )}

      {tab === "suite" && (
        <div className="grid gap-6">
          <section className="card">
            <h2 className="mb-3 text-base font-semibold">Analyst Family (Web + CLI + MCP)</h2>
            <div className="grid gap-3 sm:grid-cols-2 lg:grid-cols-4">
              <button type="button" className="card text-left transition hover:-translate-y-0.5 hover:border-accent" onClick={() => onNavigate("oa")}>
                <div className="flex items-center gap-2.5">
                  <MicroscopeIcon suite="oa" size={30} />
                  <div className="font-semibold">Omics Analyst (oa)</div>
                </div>
                <p className="mt-2 text-xs text-muted">Proteómica, metabolómica, RNA-seq, microbioma, DIABLO/MOFA2 y Single-Cell Pseudobulk + L-R.</p>
              </button>
              <button type="button" className="card text-left transition hover:-translate-y-0.5 hover:border-accent" onClick={() => onNavigate("la")}>
                <div className="flex items-center gap-2.5">
                  <MicroscopeIcon suite="la" size={30} />
                  <div className="font-semibold">Lab Analyst (la)</div>
                </div>
                <p className="mt-2 text-xs text-muted">Potencia, aleatorización, placas LC-MS, DoE, 4PL/IC50, qPCR, ELISA, WB, PK NCA e histología.</p>
              </button>
              <button type="button" className="card text-left transition hover:-translate-y-0.5 hover:border-accent" onClick={() => onNavigate("ma")}>
                <div className="flex items-center gap-2.5">
                  <MicroscopeIcon suite="ma" size={30} />
                  <div className="font-semibold">Med Analyst (ma)</div>
                </div>
                <p className="mt-2 text-xs text-muted">Tamaño muestral, RCT, Tabla 1, KM/Cox/Fine-Gray, ROC/DCA, LMM, PSM, meta-análisis y radiómica.</p>
              </button>
              <button type="button" className="card text-left transition hover:-translate-y-0.5 hover:border-accent" onClick={() => onNavigate("kb")}>
                <div className="flex items-center gap-2.5">
                  <MicroscopeIcon suite="hub" size={30} />
                  <div className="font-semibold">CraftBio KB SQL &amp; Lit</div>
                </div>
                <p className="mt-2 text-xs text-muted">SQLite federado read-only, métricas certificadas, auditoría de privacidad y literatura ResearchFW.</p>
              </button>
            </div>
          </section>

          <section className="card">
            <h2 className="mb-1 text-base font-semibold">CraftBio Desktop Apps (Local Launcher)</h2>
            <Help>Lanza las herramientas nativas Rust/Desktop de la suite CraftBio instaladas en <code>~/.local/bin</code>.</Help>
            <div className="grid gap-3 sm:grid-cols-2 md:grid-cols-3 lg:grid-cols-5">
              {(hub?.desktop_apps ?? []).map((app) => (
                <button
                  key={app.id}
                  type="button"
                  disabled={!app.available}
                  onClick={() => void launchDesktop(app.id)}
                  className={`rounded-xl border p-3 text-left transition ${
                    app.available ? "border-line hover:border-accent" : "cursor-not-allowed border-line/50 opacity-50"
                  }`}
                >
                  <div className="flex items-center justify-between gap-2">
                    <span className="font-semibold text-sm">{app.label}</span>
                    <span className={`chip text-[10px] ${app.available ? "border-ok/40 text-ok" : ""}`}>
                      {app.available ? "ready" : "not found"}
                    </span>
                  </div>
                </button>
              ))}
            </div>
          </section>
        </div>
      )}
    </div>
  );
}
