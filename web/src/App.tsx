import { useCallback, useEffect, useMemo, useRef, useState } from "react";
import { api, type Hydration, type ModuleInfo, type ProfileInfo } from "./api";
import { ProfileContext } from "./profile";
import { CraftbioHubPage } from "./pages/CraftbioHubPage";
import { DataCheckPage } from "./pages/DataCheck";
import { DataEditorPage } from "./pages/DataEditor";
import { DataFilterPage } from "./pages/DataFilter";
import { DomainWorkspace } from "./pages/DomainWorkspace";
import { MissingValuePage } from "./pages/MissingValue";
import { Home } from "./pages/Home";
import { KbSqlPage } from "./pages/KbSqlPage";
import { NormalizationPage } from "./pages/Normalization";
import { Placeholder } from "./pages/Placeholder";
import { UploadPage } from "./pages/Upload";
import { VolcanoPage } from "./pages/VolcanoPage";
import { ClassicalRocPage, MultiRocPage, TesterPage } from "./pages/Biomarker";
import { DownloadPage } from "./pages/Download";
import { ModelPage } from "./pages/ModelPage";
import { RecipePage } from "./pages/RecipePage";
import { RunsPage } from "./pages/RunsPage";
import { TimerChip } from "./components/TimerChip";
import { EnrichmentPage } from "./pages/EnrichmentPage";
import { CountNormPage, GeneFilterPage } from "./pages/CountsPages";
import { AnalysisPage } from "./components/AnalysisPage";
import { ChemoPage } from "./components/ChemoPage";
import { HeatmapPage } from "./components/HeatmapPage";
import { CommandPalette, type PaletteTarget } from "./components/CommandPalette";
import { MicroscopeIcon } from "./components/MicroscopeIcon";
import { SchemaAnalysisPage } from "./components/SchemaAnalysisPage";
import { SuiteGuideModal } from "./components/SuiteGuideModal";
import { SPECS } from "./pages/specs";

// Árbol lateral al estilo MetaboAnalyst. `ticket` = dónde llega lo que aún no está.
export interface NavItem {
  id: string;
  label: string;
  ticket?: string;
}
export const NAV: { section?: string; items: NavItem[] }[] = [
  { items: [{ id: "upload", label: "Upload" }] },
  {
    section: "Processing",
    items: [
      { id: "datacheck", label: "Data check" },
      { id: "filter", label: "Data filter" },
      { id: "missing", label: "Missing value" },
      { id: "editor", label: "Data editor" },
    ],
  },
  { items: [{ id: "normalization", label: "Normalization" }] },
  {
    section: "Statistics",
    items: [
      { id: "foldchange", label: "Fold Change" },
      { id: "ttest", label: "T-test" },
      { id: "volcano", label: "Volcano plot" },
      { id: "anova", label: "ANOVA" },
      { id: "ebamsam", label: "EBAM / SAM" },
      { id: "correlations", label: "Correlations" },
      { id: "patternhunter", label: "PatternHunter" },
      { id: "pca", label: "PCA" },
      { id: "plsda", label: "PLSDA" },
      { id: "splsda", label: "sPLSDA" },
      { id: "oplsda", label: "OrthoPLSDA" },
      { id: "dendrogram", label: "Dendrogram" },
      { id: "heatmap", label: "Heatmap" },
      { id: "kmeans", label: "K-means" },
      { id: "som", label: "SOM" },
      { id: "randomforest", label: "RandomForest" },
      { id: "svm", label: "SVM" },
      { id: "elasticnet", label: "Elastic Net" },
      { id: "metaboanalystr", label: "MetaboAnalystR Check" },
    ],
  },
  { section: "Interpretation", items: [{ id: "enrichment", label: "Enrichment analysis" }, { id: "kbsql", label: "CraftBio KB SQL & Lit" }] },
  { section: "Results", items: [{ id: "download", label: "Download" }, { id: "recipe", label: "Recipe" }, { id: "runs", label: "Runs" }] },
];

// Multi-Omics Integration: procesado, fusión multi-bloque (DIABLO / MOFA2) y exportación multicapa.
export const NAV_MULTIOMICS: { section?: string; items: NavItem[] }[] = [
  ...NAV.slice(0, 3),
  {
    section: "Multi-Omics Integration",
    items: [
      { id: "multiomics", label: "DIABLO / MOFA2" },
      { id: "pca", label: "PCA (per block)" },
      { id: "plsda", label: "PLSDA" },
      { id: "oplsda", label: "OrthoPLSDA" },
      { id: "heatmap", label: "Heatmap" },
      { id: "correlations", label: "Correlations" },
    ],
  },
  NAV[NAV.length - 2],
  NAV[NAV.length - 1],
];

const MODULE_TO_NAV: Record<string, string> = {
  filter_missing_by_group: "filter",
  impute: "missing",
  edit_data: "editor",
  normalize: "normalization",
  fold_change: "foldchange",
  ttest: "ttest",
  de_limma: "volcano",
  de_design: "model",
  de_dream: "model",
  de_continuous: "decontinuous",
  twofactor_timeseries: "twofactor",
  ebam_sam: "ebamsam",
  multiomics_integrate: "multiomics",
  metaboanalystr_crosscheck: "metaboanalystr",
  assoc_clinical: "assoc",
  de_counts: "countde",
  counts_qc: "libqc",
  counts_filter: "genefilter",
  counts_norm: "countnorm",
  anova: "anova",
  correlations: "correlations",
  pattern_hunter: "patternhunter",
  pca: "pca",
  plsda: "plsda",
  splsda: "splsda",
  oplsda: "oplsda",
  dendrogram: "dendrogram",
  heatmap: "heatmap",
  kmeans: "kmeans",
  som: "som",
  random_forest: "randomforest",
  svm: "svm",
  elastic_net: "elasticnet",
  roc_univariate: "classicalroc",
  roc_multivariate: "multiroc",
  roc_tester: "tester",
  ml_nested: "mlnested",
  ml_added_value: "mladded",
  ml_explain: "mlshap",
  ml_diagnostics: "mldiag",
  power_analysis: "power",
  enrich_ora: "enrichment",
  enrich_gsea: "enrichment",
  enrich_msea: "enrichment",
  gsva: "enrichment",
  tf_activity: "enrichment",
  pathway_topology: "enrichment",
  subnetwork: "enrichment",
  mb_filter: "mbfilter",
  mb_normalize: "mbnorm",
  mb_composition: "stackedbar",
  mb_rarefaction: "rarefaction",
  mb_alpha: "alpha",
  mb_beta: "beta",
  mb_ancombc2: "ancombc2",
  mb_maaslin3: "maaslin3",
  mb_aldex2: "aldex2",
  mb_lefse: "lefse",
};

// Statistical Analysis [metadata table]: mismo procesado y el modelo con covariables y bloque al frente.
export const NAV_METADATA: { section?: string; items: NavItem[] }[] = [
  ...NAV.slice(0, 3),
  {
    section: "Statistics",
    items: [
      { id: "model", label: "Linear model (covariates, blocking)" },
      { id: "twofactor", label: "Two-Factor / Time-Series" },
      { id: "decontinuous", label: "Continuous exposure (limma)" },
      { id: "assoc", label: "Clinical association" },
      ...NAV[3].items.filter((i) => ["pca", "plsda", "oplsda", "heatmap", "correlations"].includes(i.id)),
    ],
  },
  NAV[NAV.length - 2],
  NAV[NAV.length - 1],
];

// Microbiome (marker / shotgun): como Marker Data Profiling de MicrobiomeAnalyst.
export const NAV_MICROBIOME: { section?: string; items: NavItem[] }[] = [
  { items: [{ id: "upload", label: "Upload" }] },
  {
    section: "Processing",
    items: [
      { id: "datacheck", label: "Data check" },
      { id: "mbfilter", label: "Data filter" },
      { id: "editor", label: "Data editor" },
    ],
  },
  { items: [{ id: "mbnorm", label: "Normalization" }] },
  {
    section: "Visual exploration",
    items: [
      { id: "stackedbar", label: "Stacked bar" },
      { id: "rarefaction", label: "Rarefaction curves" },
      { id: "alpha", label: "Alpha diversity" },
      { id: "beta", label: "Beta diversity" },
    ],
  },
  {
    section: "Differential abundance",
    items: [
      { id: "ancombc2", label: "ANCOM-BC2" },
      { id: "maaslin3", label: "MaAsLin 3" },
      { id: "aldex2", label: "ALDEx2" },
      { id: "lefse", label: "LEfSe" },
    ],
  },
  NAV[NAV.length - 1],
];

// Transcriptomics (counts): QC de librería, filtro de genes y normalización de conteos.
export const NAV_COUNTS: { section?: string; items: NavItem[] }[] = [
  { items: [{ id: "upload", label: "Upload" }] },
  {
    section: "Processing",
    items: [
      { id: "datacheck", label: "Data check" },
      { id: "libqc", label: "Library QC" },
      { id: "genefilter", label: "Gene filter" },
      { id: "editor", label: "Data editor" },
    ],
  },
  { items: [{ id: "countnorm", label: "Normalization" }] },
  {
    section: "Statistics",
    items: [
      { id: "countde", label: "Differential expression" },
      ...NAV[3].items.filter((i) => ["pca", "heatmap", "dendrogram", "correlations", "kmeans"].includes(i.id)),
    ],
  },
  NAV[NAV.length - 2],
  NAV[NAV.length - 1],
];

// Biomarker Analysis: mismo procesado y «ROC Analysis» en lugar de Statistics (como en MetaboAnalyst).
export const NAV_BIOMARKER: { section?: string; items: NavItem[] }[] = [
  ...NAV.slice(0, 3),
  {
    section: "ROC Analysis",
    items: [
      { id: "classicalroc", label: "Classical ROC" },
      { id: "multiroc", label: "Multivariate Explorer" },
      { id: "tester", label: "Tester" },
    ],
  },
  {
    section: "Machine learning",
    items: [
      { id: "mlnested", label: "Nested CV models" },
      { id: "mladded", label: "Added value vs clinical" },
      { id: "mlshap", label: "Model explanation (SHAP)" },
      { id: "mldiag", label: "Calibration & learning curve" },
      { id: "power", label: "Power analysis" },
    ],
  },
  NAV[NAV.length - 1],
];

function useTheme() {
  const [theme, setTheme] = useState<string>(() => {
    try {
      return localStorage.getItem("oa-theme") ?? "auto";
    } catch {
      return "auto";
    }
  });
  useEffect(() => {
    const root = document.documentElement;
    if (theme === "auto") root.removeAttribute("data-theme");
    else root.setAttribute("data-theme", theme);
    try {
      localStorage.setItem("oa-theme", theme);
    } catch {
      /* sin almacenamiento */
    }
  }, [theme]);
  return [theme, setTheme] as const;
}

type TopSuite = "oa" | "la" | "ma" | "hub";

function initialSuiteFromPath(): TopSuite {
  const p = window.location.pathname.toLowerCase();
  if (p.startsWith("/la")) return "la";
  if (p.startsWith("/ma")) return "ma";
  if (p.startsWith("/hub")) return "hub";
  return "oa";
}

const NAV_REQUIRED_MODULE: Record<string, string> = {
  filter: "filter_features",
  missing: "missing_values",
  editor: "edit_exclude",
  normalization: "normalize",
  foldchange: "fold_change",
  ttest: "ttest",
  volcano: "de_limma",
  anova: "anova",
  ebamsam: "ebam_sam",
  correlations: "correlations",
  patternhunter: "pattern_hunter",
  pca: "pca",
  plsda: "plsda",
  splsda: "splsda",
  oplsda: "oplsda",
  dendrogram: "dendrogram",
  heatmap: "heatmap",
  kmeans: "kmeans",
  som: "som",
  randomforest: "random_forest",
  svm: "svm",
  elasticnet: "elastic_net",
  metaboanalystr: "metaboanalystr_crosscheck",
  enrichment: "enrich_ora",
  classicalroc: "roc_univariate",
  multiroc: "roc_multivariate",
  tester: "roc_tester",
  mlnested: "ml_nested",
  mladded: "ml_added_value",
  mlshap: "ml_explain",
  mldiag: "ml_diagnostics",
  power: "power_analysis",
};

const ALWAYS_ALLOWED_NAV = new Set(["upload", "datacheck", "download", "recipe", "runs"]);
const CLASSROOM_WORKFLOWS = new Set(["Statistical Analysis [one factor]", "Biomarker Analysis"]);

export default function App() {
  const [profile, setProfile] = useState<ProfileInfo | null>(null);
  const [profileError, setProfileError] = useState<string | null>(null);
  const [suite, setSuiteState] = useState<TopSuite>(initialSuiteFromPath);
  const [module, setModule] = useState<string | null>(null);
  const [kbView, setKbView] = useState(false);
  const [project, setProject] = useState<string | null>(null);
  const [hydration, setHydration] = useState<Hydration | null>(null);
  const [page, setPage] = useState("upload");
  const [done, setDone] = useState<Set<string>>(new Set());
  // Apertura de un proyecto existente: `opening` bloquea el menú mientras llega su estado y `openSeq` numera cada
  // apertura, para descartar la respuesta de una que el usuario ya ha dejado atrás.
  const [opening, setOpening] = useState(false);
  const openSeq = useRef(0);
  const [oaPlugins, setOaPlugins] = useState<ModuleInfo[]>([]);
  const [paletteOpen, setPaletteOpen] = useState(false);
  const [guideOpen, setGuideOpen] = useState(false);
  const [pendingDomainMod, setPendingDomainMod] = useState<string | null>(null);
  const [theme, setTheme] = useTheme();
  const mark = useCallback((id: string) => setDone((d) => new Set(d).add(id)), []);
  const go = (id: string) => setPage(id);

  const isProfiled = Boolean(profile?.active);
  const allowedModules = useMemo(
    () => (profile?.active && profile.modules ? new Set(profile.modules) : null),
    [profile],
  );

  const classroomWorkflow = useCallback(
    (m: string) => (isProfiled && !CLASSROOM_WORKFLOWS.has(m) ? "Statistical Analysis [one factor]" : m),
    [isProfiled],
  );

  const loadProfile = useCallback(() => {
    setProfileError(null);
    return api
      .profile()
      .then((p) => {
        setProfile(p);
        if (p.active) {
          setSuiteState("oa");
          setKbView(false);
          document.title = p.title || "Omics Atelier Classroom";
          try {
            window.history.replaceState(null, "", "/");
          } catch {
            /* ignore */
          }
        }
      })
      .catch((e) => {
        setProfile(null);
        setProfileError(e instanceof Error ? e.message : "No se pudo cargar el perfil del servidor.");
      });
  }, []);

  useEffect(() => {
    void loadProfile();
  }, [loadProfile]);

  useEffect(() => {
    document.documentElement.dataset.suite = isProfiled ? "oa" : suite;
  }, [suite, isProfiled]);

  useEffect(() => {
    const onKey = (e: KeyboardEvent) => {
      if ((e.ctrlKey || e.metaKey) && e.key.toLowerCase() === "k") {
        e.preventDefault();
        setPaletteOpen((v) => !v);
      }
    };
    window.addEventListener("keydown", onKey);
    return () => window.removeEventListener("keydown", onKey);
  }, []);

  const handlePaletteSelect = useCallback((target: PaletteTarget) => {
    if (isProfiled) {
      if (target.suite !== "oa") return;
      if (target.oaWorkflow && !CLASSROOM_WORKFLOWS.has(target.oaWorkflow)) return;
      if (target.moduleId && allowedModules && !allowedModules.has(target.moduleId)) return;
      setKbView(false);
      setSuiteState("oa");
      if (target.oaWorkflow) setModule(target.oaWorkflow);
      if (target.moduleId && project) {
        const mapped = MODULE_TO_NAV[target.moduleId];
        if (mapped) setPage(mapped);
      }
      return;
    }
    if (target.suite === "kb") {
      setKbView(true);
      return;
    }
    setKbView(false);
    setSuiteState(target.suite);
    try {
      window.history.replaceState(null, "", target.suite === "oa" ? "/" : `/${target.suite}`);
    } catch {
      /* ignore */
    }
    if (target.suite === "oa") {
      if (target.oaWorkflow) setModule(target.oaWorkflow);
      if (target.moduleId && project) {
        const mapped = MODULE_TO_NAV[target.moduleId];
        setPage(mapped ?? `plugin:${target.moduleId}`);
      }
    } else if (target.suite === "la" || target.suite === "ma") {
      setPendingDomainMod(target.moduleId ?? null);
    }
  }, [project, isProfiled, allowedModules]);

  const setSuite = useCallback((next: TopSuite) => {
    if (isProfiled && next !== "oa") return;
    setKbView(false);
    setSuiteState(next);
    const targetPath = next === "oa" ? "/" : `/${next}`;
    try {
      window.history.replaceState(null, "", targetPath);
    } catch {
      /* ignore */
    }
  }, [isProfiled]);

  useEffect(() => {
    if (!profile || profile.active) {
      setOaPlugins([]);
      return;
    }
    api.catalog("oa", true, false).then((mods) => {
      const known = new Set([...Object.values(SPECS).map((s) => s.module), ...Object.keys(MODULE_TO_NAV), "demo_scale", "demo_fail"]);
      setOaPlugins(mods.filter((m) => m.source === "local" || !known.has(m.id)));
    }).catch(() => undefined);
  }, [profile]);

  const hydrateAndOpen = useCallback(async (name: string, targetModule?: string) => {
    const seq = ++openSeq.current;
    setKbView(false);
    setProject(name);
    setOpening(true);
    try {
      const h = await api.hydration(name);
      if (openSeq.current !== seq) return;
      setHydration(h);
      const nextDone = new Set<string>(["upload"]);
      if (h.summary.roles_confirmed) nextDone.add("datacheck");
      for (const [sid, mod] of Object.entries(h.step_modules ?? {})) {
        nextDone.add(sid);
        if (MODULE_TO_NAV[mod]) nextDone.add(MODULE_TO_NAV[mod]);
      }
      setDone(nextDone);
      if (!targetModule) {
        if (isProfiled) {
          setModule("Statistical Analysis [one factor]");
        } else {
          const layers = new Set(h.summary.blocks.map((b) => b.layer));
          if (layers.has("microbioma")) setModule("Microbiome (marker / shotgun)");
          else if (layers.has("transcriptomica")) setModule("Transcriptomics (counts)");
          else if (h.summary.blocks.length >= 2) setModule("Multi-Omics Integration");
          else setModule("Statistical Analysis [one factor]");
        }
      } else {
        setModule(classroomWorkflow(targetModule));
      }
      setPage(h.latest_run ? "runs" : h.summary.blocks.length ? "datacheck" : "upload");
    } catch {
      if (openSeq.current !== seq) return;
      setHydration(null);
      if (targetModule) setModule(classroomWorkflow(targetModule));
      setPage("upload");
    } finally {
      if (openSeq.current === seq) setOpening(false);
    }
  }, [isProfiled, classroomWorkflow]);

  const rawBaseNav =
    !isProfiled && module === "Microbiome (marker / shotgun)"
      ? NAV_MICROBIOME
      : !isProfiled && module === "Transcriptomics (counts)"
        ? NAV_COUNTS
        : module === "Biomarker Analysis"
          ? NAV_BIOMARKER
          : !isProfiled && module === "Statistical Analysis [metadata table]"
            ? NAV_METADATA
            : !isProfiled && module === "Multi-Omics Integration"
              ? NAV_MULTIOMICS
              : NAV;
  const baseNav = allowedModules
    ? rawBaseNav
        .map((g) => ({
          ...g,
          items: g.items.filter((it) => {
            if (ALWAYS_ALLOWED_NAV.has(it.id)) return true;
            const reqMod = NAV_REQUIRED_MODULE[it.id];
            return Boolean(reqMod && allowedModules.has(reqMod));
          }),
        }))
        .filter((g) => g.items.length > 0)
    : rawBaseNav;
  const nav: { section?: string; items: NavItem[] }[] =
    !isProfiled && oaPlugins.length > 0
      ? [
          ...baseNav.slice(0, -1),
          {
            section: "Extensions / Plugins",
            items: oaPlugins.map((m): NavItem => ({ id: `plugin:${m.id}`, label: m.title })),
          },
          baseNav[baseNav.length - 1],
        ]
      : baseNav;

  if (profileError) {
    return (
      <div className="flex min-h-screen items-center justify-center bg-bg p-6">
        <section className="card max-w-md text-center">
          <h1 className="text-lg font-semibold">No se pudo conectar con el servidor</h1>
          <p className="mt-2 text-sm text-muted">{profileError}</p>
          <button
            type="button"
            data-testid="profile-retry"
            className="btn-primary mt-4"
            onClick={() => void loadProfile()}
          >
            Reintentar
          </button>
        </section>
      </div>
    );
  }

  if (!profile) {
    return <div className="min-h-screen bg-bg" />;
  }

  const effectiveSuite: TopSuite = isProfiled ? "oa" : suite;
  const effectiveKb = !isProfiled && kbView;

  return (
    <ProfileContext.Provider value={profile}>
    <div className="min-h-screen">
      <header className="sticky top-0 z-10 border-b border-line bg-surface/85 backdrop-blur">
        <div className="mx-auto flex max-w-[1500px] items-center gap-3 px-4 py-2.5">
          <button
            className="flex items-center gap-2.5 cursor-pointer"
            onClick={() => {
              openSeq.current += 1; // una apertura a medias deja de mandar
              setOpening(false);
              setSuite("oa");
              setModule(null);
              setProject(null);
              setHydration(null);
              setDone(new Set());
              setPage("upload");
            }}
          >
            <MicroscopeIcon suite={effectiveSuite} size={34} className="drop-shadow-xs" />
            <div className="text-left leading-tight">
              <div className="text-base font-semibold tracking-tight">
                {isProfiled
                  ? profile.title
                  : effectiveSuite === "la"
                    ? "Lab Analyst"
                    : effectiveSuite === "ma"
                      ? "Med Analyst"
                      : effectiveSuite === "hub"
                        ? "CraftBio Hub"
                        : "Omics Analyst"}
              </div>
              {!isProfiled && (
                <div className="hidden text-[10px] font-medium uppercase tracking-wider text-muted sm:block">
                  CraftBio Analyst Suite
                </div>
              )}
            </div>
          </button>
          {!isProfiled && (
            <div className="flex items-center gap-1 rounded-xl border border-line bg-bg p-0.5 text-xs">
              {([
                ["hub", "Hub"],
                ["oa", "Omics (oa)"],
                ["la", "Lab (la)"],
                ["ma", "Med (ma)"],
              ] as const).map(([id, label]) => (
                <button
                  key={id}
                  type="button"
                  data-testid={`suite-tab-${id}`}
                  onClick={() => setSuite(id)}
                  className={`rounded-lg px-2.5 py-1 font-medium transition ${
                    !effectiveKb && effectiveSuite === id ? "bg-accent text-accent-ink" : "text-muted hover:text-ink"
                  }`}
                >
                  {label}
                </button>
              ))}
            </div>
          )}
          {effectiveSuite === "oa" && module && !effectiveKb && (
            <nav className="hidden text-sm text-muted xl:block" aria-label="Ruta">
              › <span className="text-ink">{module}</span>
              {project && <> › <span data-testid="current-project" className="text-ink">{project}</span></>}
            </nav>
          )}
          <div className="ml-auto flex items-center gap-2">
            {!isProfiled && effectiveSuite === "oa" && project && !effectiveKb && <TimerChip project={project} />}
            <button
              type="button"
              data-testid="open-command-palette"
              className="btn-ghost hidden py-1 text-xs md:inline-flex"
              onClick={() => setPaletteOpen(true)}
              title={isProfiled ? "Buscar módulo (Ctrl+K)" : "Buscar módulo o análisis en toda la suite (Ctrl+K)"}
            >
              <span>Buscar…</span>
              <kbd className="rounded border border-line bg-elevated px-1.5 py-0.5 text-[10px] text-muted">Ctrl+K</kbd>
            </button>
            {!isProfiled && (
              <>
                <button
                  type="button"
                  data-testid="open-suite-guide"
                  className="btn-ghost py-1 text-xs"
                  onClick={() => setGuideOpen(true)}
                  title="Cómo invocar por Chat/MCP y cómo añadir figuras de artículos"
                >
                  ? MCP &amp; Papers
                </button>
                <button
                  type="button"
                  data-testid="header-kb-sql"
                  className={effectiveKb ? "btn-primary py-1 text-xs" : "btn-ghost py-1 text-xs"}
                  onClick={() => setKbView((v) => !v)}
                >
                  KB SQL &amp; Lit
                </button>
                <span className="chip hidden xl:inline-flex">127.0.0.1</span>
              </>
            )}
            <select aria-label="Tema" className="field w-auto py-1 text-xs" value={theme} onChange={(e) => setTheme(e.target.value)}>
              <option value="auto">Auto</option>
              <option value="light">Claro</option>
              <option value="dark">Oscuro</option>
            </select>
          </div>
        </div>
      </header>

      {effectiveKb ? (
        <KbSqlPage onBack={() => setKbView(false)} />
      ) : effectiveSuite === "hub" ? (
        <CraftbioHubPage onNavigate={(t) => (t === "kb" ? setKbView(true) : setSuite(t))} />
      ) : effectiveSuite === "la" || effectiveSuite === "ma" ? (
        <DomainWorkspace key={effectiveSuite} domain={effectiveSuite} initialModule={pendingDomainMod} />
      ) : !module ? (
        <Home
          onOpen={(m) => setModule(classroomWorkflow(m))}
          onOpenKb={() => { if (!isProfiled) setKbView(true); }}
          onOpenProject={(p) => void hydrateAndOpen(p)}
        />
      ) : (
        <div className="mx-auto grid max-w-[1500px] gap-6 px-4 py-5 md:grid-cols-[230px_1fr]">
          <aside aria-label="Navegación" className="md:sticky md:top-16 md:self-start">
            <div className="card p-3">
              {nav.map((g, gi) => (
                <div key={gi} className="mb-1">
                  {g.section && <div className="px-2 pb-1 pt-2 text-xs font-semibold uppercase tracking-wide text-muted">{g.section}</div>}
                  {g.items.map((it) => {
                    const locked = opening || (!project && it.id !== "upload" && it.id !== "kbsql");
                    const active = page === it.id;
                    return (
                      <button
                        key={it.id}
                        data-testid={`nav-${it.id}`}
                        disabled={locked}
                        onClick={() => go(it.id)}
                        className={`flex w-full items-center justify-between rounded-lg px-2 py-1.5 text-left text-sm transition ${
                          g.section ? "pl-4" : ""
                        } ${active ? "bg-accent text-accent-ink" : "hover:bg-elevated"} disabled:opacity-40`}
                      >
                        <span>{it.label}</span>
                        {done.has(it.id) && !active && <span className="text-ok">✓</span>}
                        {it.ticket && !active && <span className="text-[10px] text-muted">{it.ticket}</span>}
                      </button>
                    );
                  })}
                </div>
              ))}
            </div>
          </aside>
          <main className="min-w-0">
            {hydration && project && hydration.name === project && hydration.runs_count > 0 && page !== "kbsql" && (
              <div className="mb-4 flex flex-wrap items-center justify-between gap-2 rounded-xl border border-accent/30 bg-accent/5 px-4 py-2 text-xs">
                <span>
                  Project <b>{project}</b> synced (Web / MCP) · <b>{hydration.runs_count}</b> run{hydration.runs_count === 1 ? "" : "s"}
                  {hydration.latest_run ? ` · latest ${hydration.latest_run}` : ""}
                </span>
                <div className="flex gap-2">
                  <button type="button" className="text-accent underline" onClick={() => go("recipe")}>Recipe</button>
                  <button type="button" className="text-accent underline" onClick={() => go("runs")}>Runs</button>
                  <button type="button" className="text-accent underline" onClick={() => go("download")}>Download</button>
                </div>
              </div>
            )}
            {page === "upload" && (
              <UploadPage
                project={project}
                onProject={setProject}
                onOpenExisting={(p) => void hydrateAndOpen(p, module ?? undefined)}
                onUploaded={() => { mark("upload"); go("datacheck"); }}
              />
            )}
            {!isProfiled && page === "kbsql" && <KbSqlPage />}
            {page === "datacheck" && project && <DataCheckPage project={project} onProceed={() => { mark("datacheck"); go(module === "Transcriptomics (counts)" ? "libqc" : module === "Microbiome (marker / shotgun)" ? "mbfilter" : "normalization"); }} />}
            {page === "filter" && project && <DataFilterPage project={project} onDone={() => mark("filter")} />}
            {page === "missing" && project && <MissingValuePage project={project} onDone={() => mark("missing")} />}
            {page === "editor" && project && <DataEditorPage project={project} onDone={() => mark("editor")} />}
            {page === "normalization" && project && <NormalizationPage project={project} onDone={() => mark("normalization")} onNext={() => go(module === "Biomarker Analysis" ? "classicalroc" : module === "Statistical Analysis [metadata table]" ? "model" : "volcano")} />}
            {!isProfiled && page === "genefilter" && project && <GeneFilterPage project={project} onDone={() => mark("genefilter")} />}
            {!isProfiled && page === "countnorm" && project && <CountNormPage project={project} onDone={() => mark("countnorm")} onNext={() => go("pca")} />}
            {!isProfiled && page === "model" && project && <ModelPage project={project} onDone={() => mark("model")} />}
            {page === "enrichment" && project && <EnrichmentPage key={project} project={project} onDone={() => mark("enrichment")} />}
            {!isProfiled && page === "countde" && project && <ModelPage key="countde" counts project={project} onDone={() => mark("countde")} />}
            {page === "download" && project && <DownloadPage key={project} project={project} />}
            {page === "recipe" && project && <RecipePage key={project} project={project} />}
            {page === "runs" && project && <RunsPage key={project} project={project} />}
            {page === "classicalroc" && project && <ClassicalRocPage project={project} onDone={() => mark("classicalroc")} />}
            {page === "multiroc" && project && <MultiRocPage project={project} onDone={() => mark("multiroc")} />}
            {!isProfiled && page === "tester" && project && <TesterPage project={project} onDone={() => mark("tester")} />}
            {(isProfiled ? ["pca", "plsda", "oplsda"] : ["pca", "plsda", "oplsda", "splsda"]).includes(page) && project && (
              <ChemoPage key={page} kind={page as "pca" | "plsda" | "oplsda" | "splsda"} project={project} onDone={() => mark(page)} />
            )}
            {page === "heatmap" && project && <HeatmapPage key="heatmap" project={project} onDone={() => mark("heatmap")} />}
            {page !== "heatmap" && SPECS[page] && (!allowedModules || allowedModules.has(SPECS[page].module)) && project && (
              <AnalysisPage key={page} spec={SPECS[page]} project={project} onDone={() => mark(page)} />
            )}
            {!isProfiled && page.startsWith("plugin:") && project && (() => {
              const mod = oaPlugins.find((m) => `plugin:${m.id}` === page);
              return mod ? <SchemaAnalysisPage key={mod.id} mod={mod} project={project} onDone={() => mark(page)} /> : null;
            })()}
            {page === "volcano" && project && <VolcanoPage project={project} onDone={() => mark("volcano")} />}
            {nav.flatMap((g) => g.items).filter((i) => i.ticket && i.id === page).map((i) => <Placeholder key={i.id} item={i} />)}
          </main>
        </div>
      )}
      <CommandPalette open={paletteOpen} onClose={() => setPaletteOpen(false)} onSelect={handlePaletteSelect} />
      {!isProfiled && <SuiteGuideModal open={guideOpen} onClose={() => setGuideOpen(false)} />}
    </div>
    </ProfileContext.Provider>
  );
}
