import Plotly from "plotly.js-dist-min";
import { useEffect, useRef } from "react";

export interface VolcanoPoint {
  id: string;
  logFC: number;
  p: number;
  q: number;
  ave?: number;
}

const PALETTES: Record<string, { up: string; down: string; ns: string }> = {
  okabe_ito: { up: "#D55E00", down: "#0072B2", ns: "#9AA3B8" },
  viridis: { up: "#FDE725", down: "#440154", ns: "#9AA3B8" },
  cividis: { up: "#FFEA46", down: "#00204D", ns: "#9AA3B8" },
  nature_blue_coral: { up: "#E64B35", down: "#3C5488", ns: "#9AA3B8" },
  classic: { up: "#E8318A", down: "#E8318A", ns: "#8A8A8A" },
};

// Con ma = true dibuja el MA plot (media de expresión frente a log2FC) con la misma clasificación.
// Volcano al estilo de MetaboAnalyst 6: DOWN / Non-SIG / UP con umbrales de FC y de p (o q) discontinuos.
export function Volcano({
  points,
  pThreshold,
  fcThreshold = 1,
  useFdr = true,
  palette,
  title,
  onPick,
  ma = false,
}: {
  points: VolcanoPoint[];
  pThreshold: number;
  fcThreshold?: number;
  useFdr?: boolean;
  palette: string;
  title: string;
  onPick?: (id: string) => void;
  ma?: boolean;
}) {
  const ref = useRef<HTMLDivElement>(null);
  useEffect(() => {
    const el = ref.current;
    if (!el) return;
    const col = PALETTES[palette] ?? PALETTES.okabe_ito;
    const css = getComputedStyle(document.documentElement);
    const ink = css.getPropertyValue("--ink").trim() || "#141824";
    const line = css.getPropertyValue("--line").trim() || "#e1e5ef";
    const lfc = Math.log2(fcThreshold);
    const sig = (d: VolcanoPoint) => (useFdr ? d.q : d.p) < pThreshold;
    const groups = [
      { name: "DOWN", color: col.down, f: (d: VolcanoPoint) => sig(d) && d.logFC <= -lfc },
      { name: "Non-SIG", color: col.ns, f: (d: VolcanoPoint) => !(sig(d) && Math.abs(d.logFC) >= lfc) },
      { name: "UP", color: col.up, f: (d: VolcanoPoint) => sig(d) && d.logFC >= lfc },
    ];
    const traces = groups.map((g) => {
      const d = points.filter(g.f);
      return {
        type: "scattergl",
        mode: "markers",
        name: `${g.name} (${d.length})`,
        x: d.map((v) => (ma ? (v.ave ?? 0) : v.logFC)),
        y: d.map((v) => (ma ? v.logFC : -Math.log10(v.p))),
        customdata: d.map((v) => v.id),
        text: d.map((v) => `${v.id}<br>log2FC ${v.logFC.toFixed(2)} · p ${v.p.toExponential(2)} · q ${v.q.toExponential(2)}`),
        hovertemplate: "%{text}<extra></extra>",
        marker: { color: g.color, size: 6, opacity: 0.85 },
      };
    });
    // umbral horizontal: el p más alto que sigue siendo significativo
    const sigP = points.filter(sig).map((d) => d.p);
    const yLine = sigP.length ? -Math.log10(Math.max(...sigP)) : -Math.log10(pThreshold);
    const dash = { color: ink, width: 1, dash: "dash" };
    void Plotly.react(
      el,
      traces,
      {
        title: { text: title, font: { size: 14, color: ink } },
        paper_bgcolor: "rgba(0,0,0,0)",
        plot_bgcolor: "rgba(0,0,0,0)",
        font: { family: "Inter Variable, system-ui, sans-serif", color: ink, size: 12 },
        xaxis: { title: { text: ma ? "Mean log2 expression" : "log2(FC)" }, gridcolor: line, zerolinecolor: line },
        yaxis: { title: { text: ma ? "log2(FC)" : "-log10(p)" }, gridcolor: line, zerolinecolor: line },
        shapes: ma ? [
          { type: "line", xref: "paper", x0: 0, x1: 1, y0: 0, y1: 0, line: { color: ink, width: 1 } },
          ...(lfc > 0 ? [lfc, -lfc].map((y) => ({ type: "line", xref: "paper", x0: 0, x1: 1, y0: y, y1: y, line: dash })) : []),
        ] : [
          { type: "line", xref: "paper", x0: 0, x1: 1, y0: yLine, y1: yLine, line: dash },
          ...(lfc > 0
            ? [
                { type: "line", yref: "paper", y0: 0, y1: 1, x0: lfc, x1: lfc, line: dash },
                { type: "line", yref: "paper", y0: 0, y1: 1, x0: -lfc, x1: -lfc, line: dash },
              ]
            : []),
        ],
        legend: { orientation: "h", y: 1.12, title: { text: "Status " } },
        margin: { l: 56, r: 16, t: 56, b: 48 },
        height: 480,
      },
      { displaylogo: false, responsive: true, toImageButtonOptions: { format: "svg" } },
    );
    const handler = (ev: { points?: { customdata?: string }[] }) => {
      const id = ev.points?.[0]?.customdata;
      if (id && onPick) onPick(id);
    };
    (el as unknown as { on?: (e: string, f: typeof handler) => void }).on?.("plotly_click", handler);
  }, [points, pThreshold, fcThreshold, useFdr, palette, title, onPick, ma]);
  useEffect(() => {
    const el = ref.current;
    return () => {
      if (el) Plotly.purge(el);
    };
  }, []);
  return <div ref={ref} data-testid={ma ? "ma-plot" : "volcano"} className="w-full" />;
}
