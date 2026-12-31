import Plotly from "plotly.js-dist-min";
import { useEffect, useMemo, useRef, useState } from "react";
import { api, followJob, type ResultTable, type Summary } from "../api";
import { paramDefault, paramMax, useProfile } from "../profile";
import { ErrorBox, Help } from "./ErrorBox";
import { FeatureView } from "./FeatureView";
import { ImageOptions } from "./ImageOptions";
import { plotBase } from "./plotTheme";

const PLOTLY_SCALES: Record<string, [number, string][]> = {
  rdbu: [[0, "#2166AC"], [0.5, "#F7F7F7"], [1, "#B2182B"]],
  bwm: [[0, "#0000FF"], [0.5, "#FFFFFF"], [1, "#FF0000"]],
  bluered: [[0, "#0571B0"], [0.5, "#F7F7F7"], [1, "#CA0020"]],
  viridis: [[0, "#440154"], [0.25, "#3B528B"], [0.5, "#21918C"], [0.75, "#5EC962"], [1, "#FDE725"]],
  cividis: [[0, "#00204C"], [0.25, "#414D6B"], [0.5, "#7C7B78"], [0.75, "#BCAF6F"], [1, "#FFEA46"]],
};

export function HeatmapPage({ project, onDone }: { project: string; onDone: () => void }) {
  const profile = useProfile();
  const [summary, setSummary] = useState<Summary | null>(null);
  const [topN, setTopN] = useState(() => paramDefault(profile, "heatmap", "top_n", 50));
  const [rankBy, setRankBy] = useState("anova");
  const [distance, setDistance] = useState("euclidean");
  const [method, setMethod] = useState("ward.D2");
  const [palette, setPalette] = useState("rdbu");
  const [scaleRows, setScaleRows] = useState(true);
  const [clusterRows, setClusterRows] = useState(true);
  const [clusterSamples, setClusterSamples] = useState(true);
  const [showDendrograms, setShowDendrograms] = useState(true);
  const [groupAverages, setGroupAverages] = useState(false);
  const [annCols, setAnnCols] = useState<Set<string>>(new Set());

  const [busy, setBusy] = useState(false);
  const [runId, setRunId] = useState<string | null>(null);
  const [table, setTable] = useState<ResultTable | null>(null);
  const [features, setFeatures] = useState<ResultTable | null>(null);
  const [figures, setFigures] = useState<string[]>([]);
  const [warnings, setWarnings] = useState<string[]>([]);
  const [viewTab, setViewTab] = useState<"both" | "dendrograms" | "interactive">("both");
  const [feature, setFeature] = useState<string | null>(null);
  const [error, setError] = useState<string | null>(null);
  const plotRef = useRef<HTMLDivElement>(null);

  useEffect(() => {
    api.summary(project).then(setSummary).catch((e) => setError(e.message));
  }, [project]);

  const extraDesignCols = useMemo(
    () => Object.keys(summary?.design_columns ?? {}).filter((c) => c !== "group" && c !== "sample_id"),
    [summary],
  );

  const submit = async () => {
    if (!summary) return;
    setBusy(true);
    setError(null);
    try {
      const params = {
        block: summary.blocks[0].name,
        top_n: topN,
        rank_by: rankBy,
        distance,
        method,
        scale_rows: scaleRows,
        cluster_rows: clusterRows,
        cluster_samples: clusterSamples,
        show_dendrograms: showDendrograms,
        group_averages: groupAverages,
        palette,
        annotation_cols: [...annCols],
      };
      const run = await followJob((await api.upsertStep(project, "heatmap", "heatmap", params)).job);
      const man = (await api.manifest(project, run)) as unknown as {
        steps: { id: string; figures?: Record<string, string[]>; warnings?: string[] }[];
      };
      const st = man.steps.find((s) => s.id === "heatmap");
      setFigures(Object.values(st?.figures ?? {}).flat().map((x) => x.replace(/^figures\//, "")));
      setWarnings(([] as string[]).concat(st?.warnings ?? []));
      const [hm, ft] = await Promise.all([
        api.result(project, run, "heatmap__heatmap.parquet", 200000),
        api.result(project, run, "heatmap__features.parquet", 2500).catch(() => null),
      ]);
      setTable(hm);
      setFeatures(ft);
      setRunId(run);
      onDone();
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  useEffect(() => {
    const el = plotRef.current;
    if (!el || !table || viewTab === "dendrograms") return;
    const col = (name: string) => table.columns.indexOf(name);
    const ro = col("row_order");
    const co = col("col_order");
    if (ro < 0 || co < 0 || !table.rows.length) return;
    const nr = Math.max(...table.rows.map((r) => Number(r[ro])));
    const nc = Math.max(...table.rows.map((r) => Number(r[co])));
    const rn: string[] = new Array(nr);
    const cn: string[] = new Array(nc);
    const grp: string[] = new Array(nc);
    const z: number[][] = Array.from({ length: nr }, () => new Array(nc).fill(0));
    table.rows.forEach((r) => {
      const i = Number(r[ro]) - 1;
      const j = Number(r[co]) - 1;
      rn[i] = String(r[col("feature_id")]);
      cn[j] = String(r[col("sample_id")]);
      grp[j] = String(r[col("group")]);
      z[i][j] = Number(r[col("value")]);
    });
    const lim = Math.max(0.01, ...z.flat().map(Math.abs));
    const groupsU = [...new Set(grp)];
    const { layout, ink } = plotBase(`Interactive Heatmap (${rankBy} · ${distance} / ${method})`);
    const cscale = PLOTLY_SCALES[palette] ?? PLOTLY_SCALES.rdbu;
    const traces: unknown[] = [
      {
        type: "heatmap",
        z,
        x: cn,
        y: rn,
        zmin: -lim,
        zmax: lim,
        colorscale: cscale,
        hovertemplate: "<b>%{y}</b><br>%{x}: %{z:.2f}<extra></extra>",
        yaxis: "y",
      },
      {
        type: "heatmap",
        z: [grp.map((g) => groupsU.indexOf(g))],
        x: cn,
        y: ["Group"],
        showscale: false,
        colorscale: "Portland",
        text: [grp],
        hovertemplate: "%{x}: %{text}<extra></extra>",
        yaxis: "y2",
      },
    ];
    void Plotly.react(
      el,
      traces,
      {
        ...layout,
        height: Math.max(420, 14 * nr + 160),
        legend: { orientation: "h", y: 1.1, font: { color: ink } },
        yaxis: { domain: [0, 0.92], showticklabels: nr <= 85, autorange: "reversed" },
        yaxis2: { domain: [0.94, 1] },
        xaxis: { showticklabels: nc <= 60 },
      },
      { displaylogo: false, responsive: true },
    );
    (el as unknown as { on?: (e: string, f: (ev: { points?: { y?: string }[] }) => void) => void }).on?.("plotly_click", (ev) => {
      const y = ev.points?.[0]?.y;
      if (y && y !== "Group") setFeature(String(y));
    });
  }, [table, palette, rankBy, distance, method, viewTab]);

  const svgFig = figures.find((f) => f.endsWith(".svg"));

  return (
    <div className="grid gap-6">
      <section className="card">
        <h2 className="mb-1 text-lg font-semibold">Hierarchical Clustering: Heatmaps</h2>
        <Help>
          Mapa de calor con clustering jerárquico y dendrogramas reales de publicación (ComplexHeatmap) más explorador
          interactivo. Puedes rankear features por ANOVA, Welch t-test, PLS-DA VIP, |logFC|, IQR o varianza, y alternar
          el modo de medias por grupo (estilo MetaboAnalyst).
        </Help>
        <div className="grid gap-3 sm:grid-cols-2 lg:grid-cols-5">
          <div>
            <label className="label" htmlFor="hm-topn">Top features</label>
            <input id="hm-topn" data-testid="f-top_n" type="number" className="field" min={5} max={paramMax(profile, "heatmap", "top_n", 2000)} value={topN}
              onChange={(e) => setTopN(Number(e.target.value))} />
          </div>
          <div>
            <label className="label" htmlFor="hm-rank">Rank features by</label>
            <select id="hm-rank" data-testid="f-rank_by" className="field" value={rankBy} onChange={(e) => setRankBy(e.target.value)}>
              <option value="anova">ANOVA / t-test (p-value)</option>
              <option value="ttest">Welch t-test (min p-value)</option>
              <option value="plsda_vip">PLS-DA VIP score</option>
              <option value="logfc">|logFC| / Max mean diff</option>
              <option value="iqr">Inter-quartile range (IQR)</option>
              <option value="variance">Variance (unsupervised)</option>
            </select>
          </div>
          <div>
            <label className="label" htmlFor="hm-dist">Distance measure</label>
            <select id="hm-dist" data-testid="f-distance" className="field" value={distance} onChange={(e) => setDistance(e.target.value)}>
              <option value="euclidean">Euclidean</option>
              <option value="pearson">Pearson correlation</option>
              <option value="spearman">Spearman correlation</option>
            </select>
          </div>
          <div>
            <label className="label" htmlFor="hm-meth">Clustering algorithm</label>
            <select id="hm-meth" data-testid="f-method" className="field" value={method} onChange={(e) => setMethod(e.target.value)}>
              <option value="ward.D2">Ward (ward.D2)</option>
              <option value="average">Average (UPGMA)</option>
              <option value="complete">Complete</option>
              <option value="single">Single</option>
            </select>
          </div>
          <div>
            <label className="label" htmlFor="hm-pal">Color contrast</label>
            <select id="hm-pal" data-testid="f-palette" className="field" value={palette} onChange={(e) => setPalette(e.target.value)}>
              <option value="rdbu">RdBu (diverging)</option>
              <option value="bwm">MetaboAnalyst (blue-white-red)</option>
              <option value="bluered">High-contrast Blue-Red</option>
              <option value="viridis">Viridis (colorblind-safe)</option>
              <option value="cividis">Cividis (colorblind-safe)</option>
            </select>
          </div>
        </div>

        <div className="mt-3 flex flex-wrap items-center gap-4 text-sm">
          <label className="flex items-center gap-1.5">
            <input type="checkbox" data-testid="f-cluster_rows" checked={clusterRows} onChange={(e) => setClusterRows(e.target.checked)} />
            Cluster features (rows)
          </label>
          <label className="flex items-center gap-1.5">
            <input type="checkbox" data-testid="f-cluster_samples" checked={clusterSamples} onChange={(e) => setClusterSamples(e.target.checked)} />
            Cluster samples (columns)
          </label>
          <label className="flex items-center gap-1.5">
            <input type="checkbox" data-testid="f-show_dendrograms" checked={showDendrograms} onChange={(e) => setShowDendrograms(e.target.checked)} />
            Show dendrograms
          </label>
          <label className="flex items-center gap-1.5">
            <input type="checkbox" data-testid="f-scale_rows" checked={scaleRows} onChange={(e) => setScaleRows(e.target.checked)} />
            Standardize features (z-score)
          </label>
          <label className="flex items-center gap-1.5">
            <input type="checkbox" data-testid="f-group_averages" checked={groupAverages} onChange={(e) => setGroupAverages(e.target.checked)} />
            Show only group averages
          </label>
        </div>

        {extraDesignCols.length > 0 && !groupAverages && (
          <div className="mt-3 flex flex-wrap items-center gap-3 text-xs text-muted">
            <span className="font-medium text-ink">Top annotations:</span>
            {extraDesignCols.map((c) => (
              <label key={c} className="flex items-center gap-1">
                <input
                  type="checkbox"
                  checked={annCols.has(c)}
                  onChange={() => {
                    const n = new Set(annCols);
                    if (n.has(c)) n.delete(c);
                    else n.add(c);
                    setAnnCols(n);
                  }}
                />
                {c}
              </label>
            ))}
          </div>
        )}

        <div className="mt-4">
          <button data-testid="submit-analysis" className="btn-primary" disabled={busy || !summary} onClick={submit}>
            {busy ? "Clustering…" : "Submit"}
          </button>
        </div>
        <ErrorBox error={error} />
        {warnings.map((w, i) => <p key={i} className="mt-2 text-sm text-warn">⚠ {w}</p>)}
      </section>

      {runId && table && (
        <section className="card">
          <div className="mb-3 flex flex-wrap items-center gap-2" role="tablist">
            {(
              [
                ["both", "Dendrograms + Interactive"],
                ["dendrograms", "Publication (ComplexHeatmap · Dendrograms)"],
                ["interactive", "Interactive (Plotly)"],
              ] as const
            ).map(([id, lbl]) => (
              <button
                key={id}
                role="tab"
                aria-selected={viewTab === id}
                data-testid={`hm-tab-${id}`}
                onClick={() => setViewTab(id)}
                className={`rounded-lg px-3 py-1 text-sm ${viewTab === id ? "bg-accent text-accent-ink" : "border border-line hover:bg-elevated"}`}
              >
                {lbl}
              </button>
            ))}
          </div>

          {viewTab !== "interactive" && svgFig && (
            <div className="mb-4" data-testid="heatmap-publication">
              <img
                className="mx-auto max-h-[780px] rounded-xl bg-white p-2"
                src={api.figureUrl(project, runId, svgFig)}
                alt="Clustered Heatmap with Dendrograms"
              />
            </div>
          )}

          {viewTab !== "dendrograms" && (
            <div>
              <p className="mb-1 text-xs text-muted">
                Mapa interactivo (pasa el cursor para valores exactos; clic en una fila abre Feature View):
              </p>
              <div ref={plotRef} data-testid="analysis-plot" />
            </div>
          )}

          <div className="mt-3 flex flex-wrap gap-2 text-sm">
            {figures.filter((f) => !f.endsWith(".json")).map((f) => (
              <a key={f} className="btn-ghost" href={api.figureUrl(project, runId, f)} download>
                Download {f.split(".").pop()?.toUpperCase()}
              </a>
            ))}
            <ImageOptions project={project} runId={runId} step="heatmap" figure="heatmap" />
            <a className="btn-ghost" href={api.csvUrl(project, runId, "heatmap__heatmap.parquet")} download>Matrix · CSV</a>
            {features && (
              <a className="btn-ghost" href={api.csvUrl(project, runId, "heatmap__features.parquet")} download>Ranked Features · CSV</a>
            )}
          </div>
        </section>
      )}

      {runId && features && features.rows.length > 0 && (
        <section className="card">
          <h3 className="mb-2 font-semibold">
            Selected features ({features.rows.length}) <span className="text-sm font-normal text-muted">(clic para Feature view)</span>
          </h3>
          <div className="max-h-[360px] overflow-auto">
            <table className="w-full text-sm" data-testid="heatmap-features-table">
              <thead className="sticky top-0 bg-surface text-left text-muted">
                <tr>
                  <th className="py-1.5 pr-3">Rank</th>
                  <th className="py-1.5 pr-3">Feature</th>
                  <th className="py-1.5 pr-3">Metric</th>
                  <th className="py-1.5 pr-3">Score</th>
                  <th className="py-1.5 pr-3">Cluster Row</th>
                </tr>
              </thead>
              <tbody>
                {features.rows
                  .slice()
                  .sort((a, b) => Number(a[features.columns.indexOf("rank")]) - Number(b[features.columns.indexOf("rank")]))
                  .map((r, i) => {
                    const fid = String(r[features.columns.indexOf("feature_id")]);
                    const sc = Number(r[features.columns.indexOf("score")]);
                    return (
                      <tr key={i} className="cursor-pointer border-t border-line hover:bg-elevated" onClick={() => setFeature(fid)}>
                        <td className="py-1 pr-3">{String(r[features.columns.indexOf("rank")])}</td>
                        <td className="py-1 pr-3 font-medium">{fid}</td>
                        <td className="py-1 pr-3 text-muted">{String(r[features.columns.indexOf("rank_metric")])}</td>
                        <td className="py-1 pr-3 font-mono">{Number.isFinite(sc) ? (Math.abs(sc) < 0.001 && sc !== 0 ? sc.toExponential(2) : sc.toFixed(4)) : "—"}</td>
                        <td className="py-1 pr-3">{String(r[features.columns.indexOf("row_order")])}</td>
                      </tr>
                    );
                  })}
              </tbody>
            </table>
          </div>
        </section>
      )}

      {feature && runId && <FeatureView project={project} runId={runId} feature={feature} onClose={() => setFeature(null)} />}
    </div>
  );
}
