import { useEffect, useState } from "react";
import { api } from "../api";
import { MicroscopeIcon } from "../components/MicroscopeIcon";
import { RootPicker } from "../components/RootPicker";
import { useProfile } from "../profile";

// Inicio al estilo MetaboAnalyst 6.0 / XiaLab ModuleView + integración CraftBio Suite v3.
const GROUPS: {
  title: string;
  badge: string;
  hint: string;
  modules: { id: string; name: string; desc: string; tag?: string; action?: "kb" }[];
}[] = [
  {
    title: "Statistical & Chemometric Analysis",
    badge: "Generic .csv / .tsv / .xlsx / Paste / Demo",
    hint: "Concentraciones, intensidades de picos o abundancias de proteínas. Flujo completo tipo MetaboAnalyst.",
    modules: [
      { id: "Statistical Analysis [one factor]", name: "Statistical Analysis [one factor]", tag: "Core", desc: "Univariante (FC, T-test, Volcano, ANOVA post-hoc, EBAM/SAM), quimiometría (PCA biplot/PERMANOVA, PLS-DA VIP, OPLS-DA S-plot), heatmaps con dendrogramas y ML." },
      { id: "Statistical Analysis [metadata table]", name: "Statistical Analysis [metadata table]", tag: "2-Factor / Covariates", desc: "Modelos lineales con covariables, emparejamiento, lotes, dos factores / series temporales (limma/dream) y asociación clínica continua." },
      { id: "Biomarker Analysis", name: "Biomarker Analysis", tag: "ROC & Nested CV", desc: "ROC clásica, explorador multivariante, tester con muestras no etiquetadas, Nested CV, valor añadido sobre clínica, SHAP y potencia." },
    ],
  },
  {
    title: "Proteomics & Multi-Omics Integration",
    badge: "MS Exports & Multi-Block",
    hint: "Proteome Discoverer, FragPipe, MaxQuant, DIA-NN, MS-DIAL, MZmine y fusión multi-bloque.",
    modules: [
      { id: "Statistical Analysis [one factor]", name: "Protein groups → Statistical Analysis", tag: "Proteomics", desc: "Importa exportaciones directas de PD, FragPipe, MaxQuant o DIA-NN con imputación MNAR/MinProb y análisis diferencial DEqMS/limma." },
      { id: "Multi-Omics Integration", name: "Multi-Omics Integration (DIABLO / MOFA2)", tag: "Multi-Block", desc: "Integra 2+ capas ómicas (proteómica + metabolómica + transcriptómica + clínica) sobre muestras comunes con mixOmics DIABLO y MOFA2." },
      { id: "Statistical Analysis [one factor]", name: "MetaboAnalystR 4.3 Cross-Check", tag: "Validation", desc: "Compara resultados de Omics-analyst con una ejecución local aislada de MetaboAnalystR 4.3 (sin dejar daemons Rserve activos)." },
    ],
  },
  {
    title: "Functional, Pathway & Network Analysis",
    badge: "PathCraft KG & KB v3",
    hint: "Listas anotadas o contrastes diferenciales con mapeo HCOP (humano, ratón, rata, cerdo).",
    modules: [
      { id: "Statistical Analysis [one factor]", name: "Enrichment Analysis", tag: "ORA · GSEA · MSEA", desc: "ORA, GSEA, MSEA, GSVA y actividad de reguladores (CollecTRI / PROGENy) sobre la KB local de PathCraft." },
      { id: "Statistical Analysis [metadata table]", name: "Pathway Analysis", tag: "PathCraft Bridge", desc: "Topología de vías, subred de interacciones, exportación `.craftomics.zip` con VIP/p(corr), lanzamiento en PathCraft Desktop y sellado en KB v3." },
    ],
  },
  {
    title: "Counts: Transcriptomics & Microbiome",
    badge: "RNA-seq & Marker / Shotgun",
    hint: "Matrices de conteos enteros, Salmon/kallisto, ASV/OTU, BIOM, QIIME 2, MetaPhlAn y HUMAnN.",
    modules: [
      { id: "Transcriptomics (counts)", name: "Transcriptomics (counts)", tag: "RNA-seq", desc: "QC de librería, filterByExpr, TMM/VST; limma-voom, DESeq2 y edgeR con covariables y emparejamiento." },
      { id: "Microbiome (marker / shotgun)", name: "Microbiome Analysis", tag: "MicrobiomeAnalyst", desc: "Composición, rarefacción, diversidad alfa/beta con PERMANOVA, ANCOM-BC2, MaAsLin 3, ALDEx2 y LEfSe." },
    ],
  },
  {
    title: "CraftBio Suite v3 · Knowledge & Literature",
    badge: "Local SQL & ResearchFW",
    hint: "Explora la base de conocimiento multicapa (L0/L1/L2) y tus fichas bibliográficas sin salir de la interfaz.",
    modules: [
      { id: "__kb_sql__", name: "CraftBio KB SQL & Literature", tag: "Read-Only SQL", action: "kb", desc: "Métricas certificadas de kb_ontology.yaml, consultas SQL SELECT/WITH auditadas con Privacy Scope y buscador semántico ResearchFW." },
    ],
  },
];

const CLASSROOM_GROUPS: {
  title: string;
  badge: string;
  hint: string;
  modules: { id: string; name: string; desc: string; tag?: string; action?: "kb" }[];
}[] = [
  {
    title: "Statistical & Chemometric Analysis",
    badge: ".csv / .tsv / .txt / .xlsx / Paste / Demo",
    hint: "Proteómica y metabolómica tabular: flujo completo de docencia.",
    modules: [
      { id: "Statistical Analysis [one factor]", name: "Statistical Analysis [one factor]", tag: "Core", desc: "Univariante (FC, T-test, Volcano, ANOVA post-hoc, PatternHunter, correlaciones), quimiometría (PCA, PLS-DA VIP, OPLS-DA S-plot), heatmaps, dendrogramas, K-means y Random Forest." },
      { id: "Biomarker Analysis", name: "Biomarker Analysis", tag: "ROC", desc: "ROC univariante con corte óptimo Youden y explorador multivariante de biomarcadores (MCCV)." },
      { id: "Statistical Analysis [one factor]", name: "Enrichment & Pathway Analysis", tag: "ORA · MSEA", desc: "Enriquecimiento de vías (ORA / MSEA), topología de vías y subred de interacciones sobre la base docente." },
    ],
  },
];

export function Home({
  onOpen,
  onOpenKb,
  onOpenProject,
}: {
  onOpen: (module: string) => void;
  onOpenKb: () => void;
  onOpenProject: (project: string) => void;
}) {
  const profile = useProfile();
  const [projects, setProjects] = useState<string[]>([]);
  const loadProjects = () => {
    api.projects().then(setProjects).catch(() => setProjects([]));
  };
  useEffect(() => {
    loadProjects();
  }, []);

  const groups = profile.active ? CLASSROOM_GROUPS : GROUPS;

  return (
    <div className="mx-auto max-w-[1260px] px-4 py-7">
      {!profile.active && <RootPicker onChange={loadProjects} />}

      <div className="hero-card mb-6 flex flex-wrap items-center justify-between gap-4">
        <div className="flex items-center gap-3.5">
          <MicroscopeIcon suite="oa" size={46} />
          <div>
            <h1 className="text-2xl font-semibold tracking-tight">
              {profile.active ? profile.title : "Omics Analyst · Module Selection"}
            </h1>
            <p className="mt-0.5 text-sm text-muted">
              {profile.active
                ? "Entorno docente de análisis ómico reproducible. No subas datos personales ni de pacientes."
                : <>Ejecución determinista 100% local (Web + MCP sobre la misma <code>recipe.yaml</code>) · integrado con PathCraft, CraftBio KB v3 y ArtCraft.</>}
            </p>
          </div>
        </div>
        {!profile.active && (
          <button type="button" data-testid="home-kb-sql" className="btn-ghost" onClick={onOpenKb}>
            KB SQL &amp; Literature →
          </button>
        )}
      </div>

      {projects.length > 0 && (
        <section className="card mb-6 bg-bg/40 p-4">
          <div className="mb-2 flex items-center justify-between gap-2">
            <span className="text-xs font-semibold uppercase tracking-wide text-muted">
              {profile.active ? `Existing Projects (${projects.length})` : `Quick Open · Existing Web / MCP Projects (${projects.length})`}
            </span>
            <span className="text-xs text-muted">Abre e hidrata receta, pasos completados y último run</span>
          </div>
          <div className="flex flex-wrap gap-2">
            {projects.slice(0, 12).map((p) => (
              <button key={p} data-testid={`quick-proj-${p}`} className="btn-ghost py-1.5 text-xs" onClick={() => onOpenProject(p)}>
                {p}
              </button>
            ))}
          </div>
        </section>
      )}

      <div className="grid gap-6">
        {groups.map((g) => (
          <section key={g.title}>
            <div className="mb-2.5 flex flex-wrap items-baseline gap-2.5">
              <h2 className="font-semibold">{g.title}</h2>
              <span className="chip text-[11px]">{g.badge}</span>
              <span className="text-xs text-muted">{g.hint}</span>
            </div>
            <div className="grid gap-3 sm:grid-cols-2 lg:grid-cols-3">
              {g.modules.map((m) => (
                <button
                  key={m.name}
                  data-testid={`module-${m.name}`}
                  onClick={() => (m.action === "kb" ? onOpenKb() : onOpen(m.id))}
                  className="card text-left transition hover:-translate-y-0.5 hover:border-accent"
                >
                  <div className="flex items-center justify-between gap-2">
                    <span className="font-medium">{m.name}</span>
                    {m.tag && <span className="chip text-[11px] text-accent">{m.tag}</span>}
                  </div>
                  <p className="mt-1.5 text-sm text-muted">{m.desc}</p>
                </button>
              ))}
            </div>
          </section>
        ))}
      </div>
    </div>
  );
}
