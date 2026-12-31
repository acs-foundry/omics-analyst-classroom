import { useState } from "react";
import { api, type Json } from "../api";
import { ErrorBox } from "./ErrorBox";

const BC_PRESETS = [
  { id: "human-plasma-ckd", label: "Human Plasma · CKD" },
  { id: "human-serum-cvd", label: "Human Serum · CVD" },
  { id: "human-kidney-biopsy", label: "Human Kidney Biopsy" },
  { id: "mouse-kidney-btbr", label: "Mouse Kidney · BTBR ob/ob" },
  { id: "mouse-kidney-c57bl6j", label: "Mouse Kidney · C57BL/6J" },
  { id: "mouse-liver-obesity", label: "Mouse Liver · Obesity" },
  { id: "human-pbmc-scrna", label: "Human PBMC · scRNA" },
];

export function CraftbioExportPanel({
  project,
  runId,
  step = "",
  contrast = "",
}: {
  project: string;
  runId: string;
  step?: string;
  contrast?: string;
}) {
  const [analyze, setAnalyze] = useState(false);
  const [organ, setOrgan] = useState("");
  const [busy, setBusy] = useState<string | null>(null);
  const [res, setRes] = useState<{ file: string; n_features: number; n_mapped: number; species: string; has_vip?: boolean; analysis?: string | null } | null>(null);
  const [launchedMsg, setLaunchedMsg] = useState<string | null>(null);
  const [error, setError] = useState<string | null>(null);

  // CraftBio KB v3 commit form
  const [showKb, setShowKb] = useState(false);
  const [kbMode, setKbMode] = useState<"own" | "repository">("own");
  const [kbPreset, setKbPreset] = useState("human-plasma-ckd");
  const [kbStudyId, setKbStudyId] = useState("");
  const [kbTitle, setKbTitle] = useState("");
  const [kbAccession, setKbAccession] = useState("");
  const [kbDisease, setKbDisease] = useState("");
  const [kbComorbidities, setKbComorbidities] = useState("");
  const [kbResult, setKbResult] = useState<Json | null>(null);

  const exportBundle = async () => {
    setBusy("export");
    setError(null);
    setLaunchedMsg(null);
    try {
      const r = await fetch(`/api/projects/${project}/runs/${runId}/pathcraft`, {
        method: "POST",
        headers: { "Content-Type": "application/json" },
        body: JSON.stringify({ contrast, step, organ, analyze }),
      });
      const j = await r.json();
      if (!r.ok) throw new Error(j.detail ?? r.statusText);
      setRes(j);
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(null);
    }
  };

  const openPathcraft = async () => {
    setBusy("open");
    setError(null);
    setLaunchedMsg(null);
    try {
      const j = await api.openPathcraft(project, runId, { contrast, step, organ, analyze: false });
      setLaunchedMsg(`PathCraft Desktop launched with ${j.file}${j.has_vip ? " (VIP + p(corr) included)" : ""}.`);
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(null);
    }
  };

  const commitKb = async (dryRun: boolean) => {
    setBusy(dryRun ? "kb-dry" : "kb-commit");
    setError(null);
    setKbResult(null);
    try {
      const j = await api.commitCraftbioKb(project, runId, {
        mode: kbMode,
        study_id: kbStudyId.trim(),
        title: kbTitle.trim(),
        preset: kbPreset,
        accession: kbAccession.trim(),
        contrast,
        step,
        organ,
        disease: kbDisease.trim(),
        comorbidities: kbComorbidities.trim(),
        dry_run: dryRun,
      });
      setKbResult(j);
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(null);
    }
  };

  return (
    <div className="mt-4 rounded-xl border border-line bg-bg/40 p-4 text-sm">
      <div className="flex flex-wrap items-center gap-3">
        <span className="font-semibold">PathCraft &amp; CraftBio Suite v3</span>
        <select aria-label="Organ" className="field w-auto py-1" value={organ} onChange={(e) => setOrgan(e.target.value)}>
          <option value="">Organ (optional)</option>
          {["heart", "liver", "kidney", "vascular", "immune", "lung", "brain"].map((o) => <option key={o}>{o}</option>)}
        </select>
        <label className="flex items-center gap-1">
          <input type="checkbox" checked={analyze} onChange={(e) => setAnalyze(e.target.checked)} /> Run PathCraft CLI analysis
        </label>
        <button data-testid="export-pathcraft" className="btn-ghost py-1.5" disabled={busy !== null} onClick={exportBundle}>
          {busy === "export" ? "Exporting…" : "Export to PathCraft"}
        </button>
        <button data-testid="open-pathcraft" className="btn-primary py-1.5" disabled={busy !== null} onClick={openPathcraft}>
          {busy === "open" ? "Launching…" : "Open in PathCraft Desktop"}
        </button>
        <button type="button" data-testid="toggle-kb-commit" className="btn-ghost py-1.5" onClick={() => setShowKb((s) => !s)}>
          {showKb ? "Hide KB v3 Commit" : "Commit to CraftBio KB v3…"}
        </button>
      </div>

      {res && (
        <p className="mt-2 flex flex-wrap items-center gap-2" data-testid="pathcraft-ok">
          <a className="text-accent underline" href={`/api/projects/${project}/runs/${runId}/pathcraft/${res.file}`} download>{res.file}</a>
          <span>· {res.n_features} features, {res.n_mapped} mapped ({res.species}) · accepted by pathcraft-cli inspect</span>
          {res.has_vip && <span className="chip border-ok/40 text-ok">VIP + p(corr) included</span>}
          {res.analysis ? <span>· analysis in {res.analysis}</span> : null}
        </p>
      )}
      {launchedMsg && <p className="mt-2 text-ok">{launchedMsg}</p>}

      {showKb && (
        <div className="mt-4 grid gap-3 rounded-xl border border-line bg-surface p-4">
          <div className="flex flex-wrap items-center justify-between gap-2">
            <h4 className="font-semibold">Seal into CraftBio KB v3 (BiologicalContext v2 + SQLite mirror)</h4>
            <span className="chip">pathcraft-cli ingest-and-commit</span>
          </div>
          <div className="grid gap-3 sm:grid-cols-2 lg:grid-cols-3">
            <div>
              <label className="label" htmlFor="kb-mode">Retention mode</label>
              <select id="kb-mode" className="field py-1.5" value={kbMode} onChange={(e) => setKbMode(e.target.value as "own" | "repository")}>
                <option value="own">Own Experiment (Layer 2 + SHA-256 capsule)</option>
                <option value="repository">Public Repository (Layer 1 · interpretation only)</option>
              </select>
            </div>
            <div>
              <label className="label" htmlFor="kb-preset">BiologicalContext v2 Preset</label>
              <select id="kb-preset" className="field py-1.5" value={kbPreset} onChange={(e) => setKbPreset(e.target.value)}>
                {BC_PRESETS.map((p) => <option key={p.id} value={p.id}>{p.label} ({p.id})</option>)}
              </select>
            </div>
            <div>
              <label className="label" htmlFor="kb-sid">Study ID (optional)</label>
              <input id="kb-sid" className="field py-1.5" placeholder="OWN-MIS1-BTBR-2026" value={kbStudyId} onChange={(e) => setKbStudyId(e.target.value)} />
            </div>
            <div>
              <label className="label" htmlFor="kb-title">Study title (optional)</label>
              <input id="kb-title" className="field py-1.5" placeholder="Auto-generated from project & contrast" value={kbTitle} onChange={(e) => setKbTitle(e.target.value)} />
            </div>
            <div>
              <label className="label" htmlFor="kb-acc">Accession / Capsule</label>
              <input id="kb-acc" className="field py-1.5" placeholder={kbMode === "repository" ? "GSE142025 / PXD... (required)" : "CAPSULE:oa-... (optional)"} value={kbAccession} onChange={(e) => setKbAccession(e.target.value)} />
            </div>
            <div>
              <label className="label" htmlFor="kb-dis">Disease / Comorbidities override</label>
              <div className="grid grid-cols-2 gap-1.5">
                <input id="kb-dis" className="field py-1.5" placeholder="Disease" value={kbDisease} onChange={(e) => setKbDisease(e.target.value)} />
                <input aria-label="Comorbidities" className="field py-1.5" placeholder="Comorb. (comma)" value={kbComorbidities} onChange={(e) => setKbComorbidities(e.target.value)} />
              </div>
            </div>
          </div>
          <div className="flex flex-wrap items-center gap-2">
            <button type="button" className="btn-ghost py-1.5" disabled={busy !== null} onClick={() => void commitKb(true)}>
              {busy === "kb-dry" ? "Validating…" : "Dry-run Validate"}
            </button>
            <button type="button" data-testid="kb-commit-btn" className="btn-primary py-1.5" disabled={busy !== null} onClick={() => void commitKb(false)}>
              {busy === "kb-commit" ? "Sealing KB pack…" : "Commit to CraftBio KB v3"}
            </button>
          </div>
          {kbResult && (
            <pre className="max-h-56 overflow-auto rounded-lg bg-elevated p-3 text-xs">{JSON.stringify(kbResult, null, 2)}</pre>
          )}
        </div>
      )}

      <ErrorBox error={error} />
    </div>
  );
}
