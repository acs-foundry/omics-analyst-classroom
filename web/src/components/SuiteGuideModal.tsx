import { useEffect, useState } from "react";
import { MicroscopeIcon } from "./MicroscopeIcon";

const CHAT_SNIPPETS = [
  {
    title: "Omics Analyst (MCP: omics-analyst)",
    prompt: "Usa el MCP omics-analyst: crea el proyecto 'estudio_renal' (mouse), importa mi matriz de proteómica, normaliza (mediana + log2) y ejecuta PCA biplot, PLS-DA VIP y Volcano (Trt - Ctrl).",
  },
  {
    title: "Lab Analyst (MCP: lab-analyst)",
    prompt: "Usa el MCP lab-analyst: calcula potencia para 4 grupos (efecto d=1.2, 80%), genera aleatorización cegada por jaulas y ajusta las curvas 4PL IC50 de mi CSV (marcando compuestos inactivos como negativos).",
  },
  {
    title: "Med Analyst (MCP: med-analyst · Regla 24)",
    prompt: "Usa el MCP med-analyst: genera Tabla 1 con SMD, curvas Kaplan-Meier + Cox PH (Fine-Gray si hay riesgo competitivo) y validación ROC/calibración/DCA de mi cohorte anonimizada.",
  },
  {
    title: "CraftBio Hub + KB v3 (MCP: craftbiod)",
    prompt: "Usa el MCP craftbiod: haz un meta-análisis en KB v3 de los biomarcadores renales con ≥3 estudios, avisa de contradicciones entre especies y registra un ciclo DMTA en mi campaña.",
  },
];

const PAPER_TEMPLATE = `Quiero incorporar a Lab Analyst (o Omics/Med Analyst) el análisis estadístico y la figura de este artículo [adjunta captura o PDF de la figura].
1. Extrae exactamente el método estadístico, los parámetros configurables y el diseño visual del gráfico.
2. Crea el módulo plug-and-play con \`oa module new <nombre_modulo> --domain la --runtime python\` en \`$CRAFT_DATA_DIR/analyst-modules/la/\` (o \`oa\`/\`ma\`).
3. Implementa \`module.yaml\`, \`run.py\` (o \`run.R\`) y \`plot.py\` (o \`plot.R\`) con datos sintéticos de prueba y test automatizado.
4. Valida con \`oa module validate\` para que aparezca al instante en la web sin recompilar.`;

export function SuiteGuideModal({ open, onClose }: { open: boolean; onClose: () => void }) {
  const [tab, setTab] = useState<"chat" | "paper">("chat");
  const [copied, setCopied] = useState<string | null>(null);

  useEffect(() => {
    if (!open) return;
    const onKey = (e: KeyboardEvent) => {
      if (e.key === "Escape") onClose();
    };
    window.addEventListener("keydown", onKey);
    return () => window.removeEventListener("keydown", onKey);
  }, [open, onClose]);

  if (!open) return null;

  const copy = (id: string, text: string) => {
    void navigator.clipboard.writeText(text);
    setCopied(id);
    setTimeout(() => setCopied(null), 1800);
  };

  return (
    <div
      className="fixed inset-0 z-50 flex items-center justify-center bg-black/50 p-4 backdrop-blur-xs"
      onClick={onClose}
      data-testid="suite-guide-modal"
    >
      <div className="max-h-[88vh] w-full max-w-3xl overflow-auto rounded-2xl border border-line bg-surface p-6 shadow-2xl" onClick={(e) => e.stopPropagation()}>
        <div className="flex items-start justify-between gap-4">
          <div className="flex items-center gap-3">
            <MicroscopeIcon suite="hub" size={40} />
            <div>
              <h2 className="text-lg font-semibold">Guía rápida · Chat (MCP) &amp; Figuras de artículos</h2>
              <p className="text-xs text-muted">Misma receta reproducible entre Web (127.0.0.1:8765), Terminal (`oa`/`la`/`ma`) y Chats (Antigravity, Claude Code, Codex).</p>
            </div>
          </div>
          <button type="button" className="btn-ghost py-1 text-xs" onClick={onClose}>Cerrar</button>
        </div>

        <div className="mt-4 flex gap-2 border-b border-line pb-3">
          <button type="button" className={tab === "chat" ? "btn-primary py-1.5 text-xs" : "btn-ghost py-1.5 text-xs"} onClick={() => setTab("chat")}>
            1. Invocar desde Chat (MCP)
          </button>
          <button type="button" className={tab === "paper" ? "btn-primary py-1.5 text-xs" : "btn-ghost py-1.5 text-xs"} onClick={() => setTab("paper")}>
            2. Añadir análisis desde figuras de artículos
          </button>
        </div>

        {tab === "chat" && (
          <div className="mt-4 grid gap-3">
            <p className="text-xs text-muted">
              Tienes <b>4 servidores MCP</b> registrados simultáneamente: <code>omics-analyst</code>, <code>lab-analyst</code>, <code>med-analyst</code> y <code>craftbiod</code>. Todo proyecto creado por chat se abre e hidrata automáticamente en esta web.
            </p>
            {CHAT_SNIPPETS.map((s) => (
              <div key={s.title} className="rounded-xl border border-line bg-bg/60 p-3.5">
                <div className="flex items-center justify-between gap-2">
                  <span className="text-xs font-semibold text-accent">{s.title}</span>
                  <button type="button" className="btn-ghost py-1 text-[11px]" onClick={() => copy(s.title, s.prompt)}>
                    {copied === s.title ? "✓ Copiado" : "Copiar prompt"}
                  </button>
                </div>
                <p className="mt-1.5 text-xs leading-relaxed text-ink">{s.prompt}</p>
              </div>
            ))}
          </div>
        )}

        {tab === "paper" && (
          <div className="mt-4 grid gap-3 text-xs">
            <div className="rounded-xl border border-line bg-bg/60 p-3.5">
              <div className="font-semibold text-sm">Flujo plug-and-play (sin recompilar la web)</div>
              <ol className="mt-2 list-decimal space-y-1.5 pl-4 text-muted">
                <li>Sube una <b>captura de pantalla o PDF de la figura</b> del artículo al chat y pega la plantilla de abajo.</li>
                <li>El agente genera <code>module.yaml</code> + <code>run.py</code>/<code>run.R</code> + <code>plot.py</code>/<code>plot.R</code> en <code>$CRAFT_DATA_DIR/analyst-modules/&#123;oa,la,ma&#125;/</code>.</li>
                <li>La interfaz lee automáticamente el JSON Schema del módulo y construye el formulario, las tablas y el visor SVG en vivo (puedes marcarlo como <code>experimental</code> o <code>deprecated</code> cuando quieras).</li>
              </ol>
            </div>
            <div className="rounded-xl border border-line bg-elevated/60 p-3.5">
              <div className="mb-1.5 flex items-center justify-between">
                <span className="font-semibold text-accent">Plantilla de prompt para figura de artículo</span>
                <button type="button" className="btn-primary py-1 text-[11px]" onClick={() => copy("paper", PAPER_TEMPLATE)}>
                  {copied === "paper" ? "✓ Copiado" : "Copiar plantilla"}
                </button>
              </div>
              <pre className="whitespace-pre-wrap font-mono text-[11px] leading-relaxed">{PAPER_TEMPLATE}</pre>
            </div>
          </div>
        )}
      </div>
    </div>
  );
}
