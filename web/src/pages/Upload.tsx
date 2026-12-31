import { useEffect, useState } from "react";
import { api } from "../api";
import { ErrorBox, Help } from "../components/ErrorBox";
import { useProfile } from "../profile";

const DATA_TYPES = [
  { id: "conc", label: "Concentrations", layer: "metabolomica" },
  { id: "bins", label: "Spectral bins", layer: "metabolomica" },
  { id: "peaks", label: "Peak intensities", layer: "metabolomica" },
  { id: "prot", label: "Protein abundances", layer: "proteomica" },
  { id: "rna", label: "Gene counts (RNA-seq)", layer: "transcriptomica" },
  { id: "micro", label: "Microbiome (counts or abundances)", layer: "microbioma" },
];
const FORMATS = [
  { id: "ma_rows", label: "Samples in rows (unpaired)", format: "metaboanalyst", orientation: "samples_rows" },
  { id: "ma_cols", label: "Samples in columns (unpaired)", format: "metaboanalyst", orientation: "samples_columns" },
  { id: "pd", label: "Proteome Discoverer export (.xlsx)", format: "pd", orientation: "auto" },
  { id: "fragpipe", label: "FragPipe combined_protein.tsv", format: "fragpipe", orientation: "auto" },
  { id: "maxquant", label: "MaxQuant proteinGroups.txt", format: "maxquant", orientation: "auto" },
  { id: "diann", label: "DIA-NN pg_matrix.tsv", format: "diann", orientation: "auto" },
  { id: "msdial", label: "MS-DIAL alignment result (.txt)", format: "msdial", orientation: "auto" },
  { id: "mzmine", label: "MZmine feature list (.csv)", format: "mzmine", orientation: "auto" },
  { id: "counts", label: "Count matrix (genes in rows, integer counts)", format: "counts", orientation: "auto" },
  { id: "featurecounts", label: "featureCounts output (.txt)", format: "featurecounts", orientation: "auto" },
  { id: "salmon", label: "Salmon quant.sf files (.zip: one folder per sample, optional tx2gene.csv)", format: "salmon", orientation: "auto" },
  { id: "kallisto", label: "kallisto abundance.tsv files (.zip: one folder per sample, optional tx2gene.csv)", format: "kallisto", orientation: "auto" },
  { id: "asv", label: "ASV/OTU table (features in rows; optional taxonomy column)", format: "asv", orientation: "auto" },
  { id: "taxonomy", label: "Taxonomy table (QIIME 2 taxonomy.tsv or .qza), joined to the uploaded table", format: "taxonomy", orientation: "auto" },
  { id: "biom", label: "BIOM file (.biom, JSON or HDF5)", format: "biom", orientation: "auto" },
  { id: "qza", label: "QIIME 2 feature table (.qza)", format: "qza", orientation: "auto" },
  { id: "metaphlan", label: "MetaPhlAn merged abundance table", format: "metaphlan", orientation: "auto" },
  { id: "humann", label: "HUMAnN pathway or gene family table", format: "humann", orientation: "auto" },
  { id: "matrix", label: "Single-omics matrix (features in rows)", format: "table", orientation: "auto" },
  { id: "mixed", label: "Mixed table: clinical + omics, or design only", format: "mixed", orientation: "auto" },
];

const DEMOS = [
  { id: "proteomics_4g", title: "Proteomics (4 groups + clinical)", desc: "WT, Ob, TrtA, TrtB · 500 proteins · MNAR missingness · age/sex/glucose." },
  { id: "metabolomics_qc", title: "Metabolomics + QC pooled", desc: "3 groups (A, B, C) + 5 QC samples · 200 metabolites · injection drift & 2 batches." },
  { id: "rnaseq_counts", title: "RNA-seq Counts (2 groups)", desc: "Ctl vs Trt · 600 integer gene counts · ready for filterByExpr + limma-voom/DESeq2." },
  { id: "microbiome", title: "Microbiome (ASV + Taxonomy)", desc: "OTU count matrix with taxonomy + sample groups for alpha/beta diversity & DA." },
  { id: "multiomics_2block", title: "Multi-Omics 2-Block (Prot + Met)", desc: "Proteomics + Metabolomics + Clinical on shared S01..S16 samples for DIABLO/MOFA2." },
];

export function UploadPage({
  project,
  onProject,
  onUploaded,
  onOpenExisting,
}: {
  project: string | null;
  onProject: (p: string) => void;
  onUploaded: () => void;
  onOpenExisting?: (p: string) => void;
}) {
  const profile = useProfile();
  const visibleDataTypes = profile.active && profile.layers
    ? DATA_TYPES.filter((d) => profile.layers!.includes(d.layer))
    : DATA_TYPES;
  const visibleFormats = profile.active && profile.formats
    ? FORMATS.filter((f) => profile.formats!.includes(f.format))
    : FORMATS;
  const visibleDemos = profile.active
    ? DEMOS.filter((d) => d.id === "metabolomics_qc")
    : DEMOS;
  const acceptAttr = profile.active
    ? (profile.limits?.allowed_extensions ?? [".csv", ".tsv", ".txt", ".xlsx"]).join(",")
    : ".csv,.tsv,.txt,.xlsx,.zip,.biom,.qza";

  const [projects, setProjects] = useState<string[]>([]);
  const [name, setName] = useState("");
  const [organism, setOrganism] = useState("human");
  const [dataTier, setDataTier] = useState("internal_preclinical");
  const [mode, setMode] = useState<"file" | "paste" | "demo">("file");
  const [dataType, setDataType] = useState("conc");
  const [fmt, setFmt] = useState("ma_rows");
  const [blockName, setBlockName] = useState("");
  const [pdNormalized, setPdNormalized] = useState(false);
  const [file, setFile] = useState<File | null>(null);
  const [pastedText, setPastedText] = useState("");
  const [busy, setBusy] = useState(false);
  const [error, setError] = useState<string | null>(null);

  useEffect(() => {
    api.projects().then(setProjects).catch(() => undefined);
  }, []);

  const create = async () => {
    setError(null);
    try {
      const sensitivity = profile.active ? "internal" : dataTier === "clinical_anon_l2" ? "clinical" : "internal";
      await api.createProject(name, organism, sensitivity, profile.active ? undefined : dataTier);
      onProject(name);
    } catch (e) {
      setError((e as Error).message);
    }
  };

  const submitFile = async () => {
    if (!project || !file) return;
    setBusy(true);
    setError(null);
    const f = FORMATS.find((x) => x.id === fmt)!;
    const layer = DATA_TYPES.find((x) => x.id === dataType)!.layer;
    const fields: Record<string, string> = { layer, format: f.format, orientation: f.orientation };
    if (blockName.trim()) fields.block = blockName.trim();
    else if (f.id === "mixed") fields.block = `${layer}_${Date.now() % 100000}`;
    if (f.id === "pd") fields.pd_columns = pdNormalized ? "normalized" : "abundance";
    try {
      await api.upload(project, file, fields);
      onUploaded();
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  const submitPaste = async () => {
    if (!project || !pastedText.trim()) return;
    setBusy(true);
    setError(null);
    const f = FORMATS.find((x) => x.id === fmt)!;
    const layer = DATA_TYPES.find((x) => x.id === dataType)!.layer;
    try {
      await api.pasteTable(project, {
        text: pastedText,
        layer,
        format: f.format,
        orientation: f.orientation === "samples_columns" ? "features_rows" : f.orientation,
        block: blockName.trim() || undefined,
      });
      onUploaded();
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  const runDemo = async (demoId: string) => {
    if (!project) return;
    setBusy(true);
    setError(null);
    try {
      await api.loadDemo(project, demoId);
      onUploaded();
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  return (
    <div className="grid gap-6">
      {profile.active && (
        <div className="rounded-xl border border-warn/40 bg-warn/10 px-4 py-2.5 text-sm" data-testid="privacy-notice">
          No subas datos personales ni de pacientes.
        </div>
      )}
      <section className="card">
        <h2 className="mb-3 text-lg font-semibold">Project</h2>
        {project ? (
          <p className="text-sm">Trabajando en <b>{project}</b>. Puedes subir varios bloques (p. ej. proteómica + metabolómica + clínica) en el mismo proyecto.</p>
        ) : (
          <div className="grid gap-4 lg:grid-cols-2">
            <div className="grid gap-3">
              <div>
                <label className="label" htmlFor="pname">New project name</label>
                <input id="pname" data-testid="project-name" className="field" placeholder="minúsculas, números, - o _" value={name} onChange={(e) => setName(e.target.value)} />
              </div>
              <div className={profile.active ? "grid gap-3" : "grid grid-cols-2 gap-3"}>
                <div>
                  <label className="label" htmlFor="org">Organism</label>
                  <select id="org" className="field" value={organism} onChange={(e) => setOrganism(e.target.value)}>
                    <option value="human">Human (Homo sapiens)</option>
                    <option value="mouse">Mouse (Mus musculus)</option>
                    <option value="pig">Pig (Sus scrofa)</option>
                    <option value="rat">Rat (Rattus norvegicus)</option>
                    <option value="other">Other species</option>
                  </select>
                </div>
                {!profile.active && (
                  <div>
                    <label className="label" htmlFor="sens">Data tier &amp; Privacy (KB v3)</label>
                    <select id="sens" className="field" value={dataTier} onChange={(e) => setDataTier(e.target.value)}>
                      <option value="internal_preclinical">Preclinical / Internal (L2)</option>
                      <option value="public_repository_l1">Public Repository (GEO/PRIDE · L1)</option>
                      <option value="clinical_anon_l2">Clinical Anonymized (Patients · Regla 24)</option>
                    </select>
                  </div>
                )}
              </div>
              <button data-testid="create-project" className="btn-primary w-fit" disabled={!name} onClick={create}>Create</button>
            </div>
            <div>
              <div className="label">{profile.active ? "Open existing project" : "Open existing (Web or MCP project)"}</div>
              {projects.length === 0 && <p className="text-sm text-muted">No hay proyectos todavía.</p>}
              <div className="flex flex-wrap gap-2">
                {projects.map((p) => (
                  <button key={p} className="btn-ghost" onClick={() => (onOpenExisting ? onOpenExisting(p) : onProject(p))}>{p}</button>
                ))}
              </div>
            </div>
          </div>
        )}
        <ErrorBox error={project ? null : error} />
      </section>

      {project && (
        <section className="card">
          <div className="mb-3 flex flex-wrap items-center justify-between gap-2">
            <h2 className="text-lg font-semibold">Load your data</h2>
            <div className="flex gap-1.5">
              <button type="button" data-testid="upload-tab-file" className={mode === "file" ? "btn-primary py-1.5 text-xs" : "btn-ghost py-1.5 text-xs"} onClick={() => setMode("file")}>Upload File</button>
              <button type="button" data-testid="upload-tab-paste" className={mode === "paste" ? "btn-primary py-1.5 text-xs" : "btn-ghost py-1.5 text-xs"} onClick={() => setMode("paste")}>Paste Table (TSV/CSV)</button>
              <button type="button" data-testid="upload-tab-demo" className={mode === "demo" ? "btn-primary py-1.5 text-xs" : "btn-ghost py-1.5 text-xs"} onClick={() => setMode("demo")}>1-Click Demo Datasets</button>
            </div>
          </div>

          {mode !== "demo" && (
            <>
              <Help>
                Formato genérico: la primera columna es el nombre de la muestra y la segunda, la clase (grupo). Las
                muestras con clase <b>QC</b> o <b>BLANK</b> se usan para el control de calidad. Valores numéricos; vacío o NA = faltante.
              </Help>
              <div className="grid gap-5 lg:grid-cols-2">
                <fieldset>
                  <legend className="label">Data type</legend>
                  {visibleDataTypes.map((d) => (
                    <label key={d.id} className="flex items-center gap-2 py-0.5 text-sm">
                      <input type="radio" name="dtype" checked={dataType === d.id} onChange={() => setDataType(d.id)} /> {d.label}
                    </label>
                  ))}
                  <div className="mt-3">
                    <label className="label" htmlFor="block-name">Block name (optional · useful for multi-omics)</label>
                    <input id="block-name" className="field max-w-xs py-1.5" placeholder="e.g. proteomica, lipidomica" value={blockName} onChange={(e) => setBlockName(e.target.value)} />
                  </div>
                </fieldset>
                <fieldset>
                  <legend className="label">Format</legend>
                  {visibleFormats.map((f) => (
                    <label key={f.id} className="flex items-center gap-2 py-0.5 text-sm">
                      <input type="radio" name="fmt" data-testid={`fmt-${f.id}`} checked={fmt === f.id} onChange={() => setFmt(f.id)} /> {f.label}
                    </label>
                  ))}
                  {fmt === "pd" && (
                    <label className="mt-1 flex items-center gap-2 pl-6 text-sm">
                      <input type="checkbox" data-testid="pd-normalized" checked={pdNormalized} onChange={(e) => setPdNormalized(e.target.checked)} />
                      Use the facility&apos;s normalized abundances (Abundances Normalized)
                    </label>
                  )}
                </fieldset>
              </div>
            </>
          )}

          {mode === "file" && (
            <div className="mt-4 flex flex-wrap items-center gap-3">
              <input data-testid="file-input" type="file" accept={acceptAttr} className="field max-w-md" onChange={(e) => setFile(e.target.files?.[0] ?? null)} />
              <button data-testid="upload" className="btn-primary" disabled={!file || busy} onClick={submitFile}>{busy ? "Uploading…" : "Submit"}</button>
            </div>
          )}

          {mode === "paste" && (
            <div className="mt-4 grid gap-3">
              <label className="label" htmlFor="paste-area">Paste directly from Excel / LibreOffice / TSV / CSV</label>
              <textarea
                id="paste-area"
                data-testid="paste-textarea"
                className="field min-h-40 font-mono text-xs"
                placeholder={"Sample\tLabel\tMet1\tMet2\tMet3\nS1\tControl\t12.3\t45.1\t9.8\nS2\tDisease\t24.1\t39.2\t18.5"}
                value={pastedText}
                onChange={(e) => setPastedText(e.target.value)}
              />
              <button data-testid="paste-submit" className="btn-primary w-fit" disabled={!pastedText.trim() || busy} onClick={submitPaste}>
                {busy ? "Importing…" : "Import pasted table"}
              </button>
            </div>
          )}

          {mode === "demo" && (
            <div className="grid gap-3 sm:grid-cols-2 lg:grid-cols-3">
              {visibleDemos.map((d) => (
                <button
                  key={d.id}
                  data-testid={`demo-${d.id}`}
                  disabled={busy}
                  onClick={() => void runDemo(d.id)}
                  className="rounded-xl border border-line bg-bg/50 p-4 text-left transition hover:-translate-y-0.5 hover:border-accent"
                >
                  <div className="font-medium text-sm">{d.title}</div>
                  <p className="mt-1 text-xs text-muted">{d.desc}</p>
                  <div className="mt-2 text-xs font-medium text-accent">{busy ? "Loading…" : "Load & auto-confirm →"}</div>
                </button>
              ))}
            </div>
          )}

          <ErrorBox error={error} />
        </section>
      )}
    </div>
  );
}
