import Plotly from "plotly.js-dist-min";
import { useEffect, useRef, useState } from "react";
import { api } from "../api";
import { ErrorBox } from "./ErrorBox";
import { GROUP_COLORS, plotBase } from "./plotTheme";

// Feature view: cajas por grupo de los valores originales y de los procesados, lado a lado (como en MetaboAnalyst).
export function FeatureView({ project, runId, feature, onClose }: { project: string; runId: string; feature: string; onClose: () => void }) {
  const refs = [useRef<HTMLDivElement>(null), useRef<HTMLDivElement>(null)];
  const [error, setError] = useState<string | null>(null);
  useEffect(() => {
    api.featureView(project, runId, feature).then((rows) => {
      const groups = [...new Set(rows.map((r) => r.group))];
      (["original", "normalized"] as const).forEach((k, i) => {
        const el = refs[i].current;
        if (!el) return;
        const { layout } = plotBase(k === "original" ? "Original" : "Normalized");
        const traces = groups.map((g, j) => ({
          type: "box", name: g, boxpoints: "all", jitter: 0.4, pointpos: 0,
          y: rows.filter((r) => r.group === g).map((r) => r[k]),
          marker: { color: GROUP_COLORS[j % GROUP_COLORS.length], size: 5 },
          line: { color: GROUP_COLORS[j % GROUP_COLORS.length] },
        }));
        void Plotly.react(el, traces, { ...layout, showlegend: false, height: 340 }, { displaylogo: false, responsive: true });
      });
    }).catch((e) => setError(e.message));
  }, [project, runId, feature]);
  return (
    <div role="dialog" aria-modal="true" aria-label={`Feature view ${feature}`} className="fixed inset-0 z-50 grid place-items-center bg-black/40 p-4" onClick={onClose}>
      <div className="card w-full max-w-4xl" onClick={(e) => e.stopPropagation()} data-testid="feature-view">
        <div className="mb-2 flex items-center">
          <h3 className="font-semibold">Feature view · <span className="font-mono">{feature}</span></h3>
          <button className="ml-auto text-sm text-muted" onClick={onClose}>Close</button>
        </div>
        <div className="grid gap-4 md:grid-cols-2">
          <div ref={refs[0]} />
          <div ref={refs[1]} />
        </div>
        <ErrorBox error={error} />
      </div>
    </div>
  );
}
