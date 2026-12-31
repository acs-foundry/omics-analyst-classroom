import Plotly from "plotly.js-dist-min";
import { useEffect, useRef } from "react";
import type { ResultTable } from "../api";

function useCss() {
  const css = getComputedStyle(document.documentElement);
  return { ink: css.getPropertyValue("--ink").trim() || "#141824", line: css.getPropertyValue("--line").trim() || "#e1e5ef" };
}

// Gráficos de «View result» de Normalization: densidad y cajas por muestra antes y después.
export function NormPlots({ boxes, density }: { boxes: ResultTable; density: ResultTable }) {
  const refs = [useRef<HTMLDivElement>(null), useRef<HTMLDivElement>(null)];
  const { ink, line } = useCss();
  useEffect(() => {
    const bi = (c: string) => boxes.columns.indexOf(c);
    const di = (c: string) => density.columns.indexOf(c);
    const layout = (title: string, x: string) => ({
      title: { text: title, font: { size: 13, color: ink } },
      paper_bgcolor: "rgba(0,0,0,0)", plot_bgcolor: "rgba(0,0,0,0)",
      font: { family: "Inter Variable, system-ui, sans-serif", color: ink, size: 11 },
      xaxis: { title: { text: x }, gridcolor: line, zerolinecolor: line },
      yaxis: { gridcolor: line, zerolinecolor: line, automargin: true },
      margin: { l: 70, r: 10, t: 40, b: 40 }, height: 360, showlegend: false,
    });
    ["before", "after"].forEach((stage, k) => {
      const el = refs[k].current;
      if (!el) return;
      const rows = boxes.rows.filter((r) => r[bi("stage")] === stage);
      const d = density.rows.filter((r) => r[di("stage")] === stage);
      const box = {
        type: "box", orientation: "h", y: rows.map((r) => String(r[bi("sample_id")])),
        q1: rows.map((r) => Number(r[bi("q25")])), median: rows.map((r) => Number(r[bi("q50")])),
        q3: rows.map((r) => Number(r[bi("q75")])), lowerfence: rows.map((r) => Number(r[bi("q0")])),
        upperfence: rows.map((r) => Number(r[bi("q100")])), marker: { color: k ? "#4f46e5" : "#9AA3B8" },
        xaxis: "x", yaxis: "y",
      };
      const dens = {
        type: "scatter", mode: "lines", x: d.map((r) => Number(r[di("x")])), y: d.map((r) => Number(r[di("y")])),
        fill: "tozeroy", line: { color: k ? "#4f46e5" : "#9AA3B8" }, xaxis: "x2", yaxis: "y2",
      };
      void Plotly.react(el, [box, dens], {
        ...layout(stage === "before" ? "Before normalization" : "After normalization", ""),
        grid: { rows: 2, columns: 1, pattern: "independent" },
        yaxis: { gridcolor: line, tickfont: { size: 8 } }, yaxis2: { title: { text: "Density" }, gridcolor: line },
        xaxis2: { gridcolor: line }, height: 620,
      }, { displaylogo: false, responsive: true });
    });
  }, [boxes, density, ink, line]);
  return (
    <div className="grid gap-4 lg:grid-cols-2" data-testid="norm-plots">
      <div ref={refs[0]} />
      <div ref={refs[1]} />
    </div>
  );
}
