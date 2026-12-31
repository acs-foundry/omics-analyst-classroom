import { useEffect, useMemo, useRef, useState } from "react";
import { api, type ModuleInfo } from "../api";
import { useProfile } from "../profile";
import { MicroscopeIcon, type SuiteKind } from "./MicroscopeIcon";

export interface PaletteTarget {
  suite: SuiteKind | "kb";
  moduleId?: string;
  oaWorkflow?: string;
}

interface SearchItem {
  id: string;
  label: string;
  desc: string;
  suite: SuiteKind | "kb";
  badge: string;
  target: PaletteTarget;
}

const STATIC_ITEMS: SearchItem[] = [
  { id: "hub", label: "CraftBio Hub · Campaigns & DMTA", desc: "Campañas traslacionales, hipótesis, ciclos DMTA, resultados negativos y dossier", suite: "hub", badge: "Hub", target: { suite: "hub" } },
  { id: "kb", label: "CraftBio KB SQL & Literature", desc: "Métricas certificadas, SQL SELECT/WITH federado y fichas bibliográficas ResearchFW", suite: "kb", badge: "KB SQL", target: { suite: "kb" } },
  { id: "oa-1f", label: "Statistical Analysis [one factor]", desc: "Volcano, T-test, ANOVA, PCA biplot, PLS-DA VIP, OPLS-DA, Heatmap clusterizado, ML", suite: "oa", badge: "Omics", target: { suite: "oa", oaWorkflow: "Statistical Analysis [one factor]" } },
  { id: "oa-meta", label: "Statistical Analysis [metadata table]", desc: "Covariables, limma/dream, series temporales, asociación clínica continua", suite: "oa", badge: "Omics", target: { suite: "oa", oaWorkflow: "Statistical Analysis [metadata table]" } },
  { id: "oa-bio", label: "Biomarker Analysis (ROC & Nested CV)", desc: "ROC clásica, panel multivariante, tester ciego, SHAP y potencia", suite: "oa", badge: "Omics", target: { suite: "oa", oaWorkflow: "Biomarker Analysis" } },
  { id: "oa-mo", label: "Multi-Omics Integration (DIABLO / MOFA2)", desc: "Integración multi-bloque proteómica + metabolómica + transcriptómica", suite: "oa", badge: "Omics", target: { suite: "oa", oaWorkflow: "Multi-Omics Integration" } },
  { id: "oa-rna", label: "Transcriptomics (counts)", desc: "RNA-seq limma-voom, DESeq2, edgeR, Salmon/kallisto", suite: "oa", badge: "Omics", target: { suite: "oa", oaWorkflow: "Transcriptomics (counts)" } },
  { id: "oa-mb", label: "Microbiome Analysis", desc: "Diversidad alfa/beta, PERMANOVA, ANCOM-BC2, MaAsLin 3, ALDEx2", suite: "oa", badge: "Omics", target: { suite: "oa", oaWorkflow: "Microbiome (marker / shotgun)" } },
];

export function CommandPalette({
  open,
  onClose,
  onSelect,
}: {
  open: boolean;
  onClose: () => void;
  onSelect: (target: PaletteTarget) => void;
}) {
  const profile = useProfile();
  const [query, setQuery] = useState("");
  const [catalog, setCatalog] = useState<ModuleInfo[]>([]);
  const inputRef = useRef<HTMLInputElement>(null);

  useEffect(() => {
    if (!open) return;
    setQuery("");
    setTimeout(() => inputRef.current?.focus(), 20);
    if (catalog.length === 0) {
      api.catalog("", true, false).then(setCatalog).catch(() => undefined);
    }
  }, [open, catalog.length]);

  useEffect(() => {
    if (!open) return;
    const onKey = (e: KeyboardEvent) => {
      if (e.key === "Escape") onClose();
    };
    window.addEventListener("keydown", onKey);
    return () => window.removeEventListener("keydown", onKey);
  }, [open, onClose]);

  const items = useMemo<SearchItem[]>(() => {
    const allowedStatic = profile.active
      ? STATIC_ITEMS.filter((it) => it.id === "oa-1f" || it.id === "oa-bio")
      : STATIC_ITEMS;
    const allowedMods = profile.active && profile.modules ? new Set(profile.modules) : null;
    const dyn: SearchItem[] = catalog
      .filter((m) => !profile.active || ((m.domain?.[0] ?? "oa") === "oa" && (!allowedMods || allowedMods.has(m.id))))
      .map((m) => {
        const dom = (m.domain?.[0] ?? "oa") as SuiteKind;
        const valStatus = m.validation?.status || "";
        return {
          id: `mod-${m.id}`,
          label: m.title,
          desc: `${m.id} · ${m.ui?.section ?? dom.toUpperCase()} · ${(m.runtime ?? "r").toUpperCase()}${valStatus ? ` · ${valStatus}` : ""}${m.ui?.help ? ` — ${m.ui.help}` : ""}`,
          suite: dom,
          badge: `${dom.toUpperCase()}${valStatus === "experimental" ? " · exp" : ""}`,
          target: dom === "oa" ? { suite: "oa", oaWorkflow: "Statistical Analysis [one factor]", moduleId: m.id } : { suite: dom, moduleId: m.id },
        };
      });
    return [...allowedStatic, ...dyn];
  }, [catalog, profile]);

  const filtered = useMemo(() => {
    const q = query.trim().toLowerCase();
    if (!q) return items.slice(0, 14);
    const terms = q.split(/\s+/).filter(Boolean);
    return items
      .filter((it) => {
        const hay = `${it.label} ${it.desc} ${it.badge}`.toLowerCase();
        return terms.every((t) => hay.includes(t));
      })
      .slice(0, 16);
  }, [items, query]);

  if (!open) return null;

  return (
    <div
      className="fixed inset-0 z-50 flex items-start justify-center bg-black/50 px-4 pt-20 backdrop-blur-xs"
      onClick={onClose}
      data-testid="command-palette"
    >
      <div className="w-full max-w-2xl overflow-hidden rounded-2xl border border-line bg-surface shadow-2xl" onClick={(e) => e.stopPropagation()}>
        <div className="flex items-center gap-3 border-b border-line px-4 py-3">
          <MicroscopeIcon suite={profile.active ? "oa" : "hub"} size={26} />
          <input
            ref={inputRef}
            data-testid="palette-input"
            className="w-full bg-transparent text-sm outline-none placeholder:text-muted"
            placeholder={
              profile.active
                ? "Buscar módulo (volcano, PCA, PLS-DA, ROC, enrichment)…"
                : "Buscar módulo o flujo (IC50, survival, histology, volcano, PCA, single-cell, radiomics, KB)…"
            }
            value={query}
            onChange={(e) => setQuery(e.target.value)}
            onKeyDown={(e) => {
              if (e.key === "Enter" && filtered[0]) {
                onSelect(filtered[0].target);
                onClose();
              }
            }}
          />
          <kbd className="rounded border border-line bg-elevated px-1.5 py-0.5 text-[10px] text-muted">ESC</kbd>
        </div>
        <div className="max-h-[420px] overflow-auto p-2">
          {filtered.length === 0 ? (
            <p className="p-4 text-center text-sm text-muted">Sin resultados para «{query}».</p>
          ) : (
            filtered.map((it) => (
              <button
                key={it.id}
                type="button"
                onClick={() => {
                  onSelect(it.target);
                  onClose();
                }}
                className="flex w-full items-start justify-between gap-3 rounded-xl px-3 py-2.5 text-left transition hover:bg-elevated"
              >
                <div className="min-w-0">
                  <div className="text-sm font-medium">{it.label}</div>
                  <div className="truncate text-xs text-muted">{it.desc}</div>
                </div>
                <span className="chip shrink-0 text-[10px] font-semibold text-accent">{it.badge}</span>
              </button>
            ))
          )}
        </div>
        <div className="flex items-center justify-between border-t border-line bg-elevated/50 px-4 py-2 text-[11px] text-muted">
          <span>Enter para abrir · Esc para cerrar</span>
          <span>{profile.active ? profile.title : "Familia Analyst: oa · la · ma · Hub"}</span>
        </div>
      </div>
    </div>
  );
}
