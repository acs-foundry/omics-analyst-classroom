import Plotly from "plotly.js-dist-min";
import { useEffect, useMemo, useRef, useState } from "react";
import { api, followJob, type ResultTable, type Summary } from "../api";
import { useProfile, paramDefault, paramMax } from "../profile";
import { ErrorBox, Help } from "./ErrorBox";
import { FeatureView } from "./FeatureView";
import { ImageOptions } from "./ImageOptions";
import { GROUP_COLORS, plotBase } from "./plotTheme";

type Kind = "pca" | "plsda" | "oplsda" | "splsda";
interface NumField {
  key: string;
  label: string;
  default: number;
  min: number;
  max: number;
  step?: number;
}
interface BoolField {
  key: string;
  label: string;
  default: boolean;
}

const SPEC: Record<
  Kind,
  {
    title: string;
    help: string;
    module: string;
    fields: NumField[];
    bools: BoolField[];
    xy: [string, string];
    supportsPair?: boolean;
    requirePair?: boolean;
  }
> = {
  pca: {
    title: "Principal Component Analysis (PCA)",
    module: "pca",
    xy: ["PC1", "PC2"],
    help: "Análisis no supervisado: Scores 2D/3D (con selector X/Y/Z), Biplot interactivo con vectores de loadings, Pairwise Overview PC1–PC5, Scree y PERMANOVA global/por pares (estilo MetaboAnalyst 6.0).",
    fields: [
      { key: "n_pcs", label: "Number of PCs", default: 5, min: 2, max: 10 },
      { key: "top_loadings", label: "Top loadings (Biplot)", default: 15, min: 3, max: 50 },
    ],
    bools: [
      { key: "show_ellipses", label: "95% confidence ellipses", default: true },
      { key: "show_labels", label: "Show sample labels", default: false },
      { key: "run_permanova", label: "Pairwise PERMANOVA", default: true },
    ],
  },
  plsda: {
    title: "Partial Least Squares - Discriminant Analysis (PLS-DA)",
    module: "plsda",
    xy: ["p1", "p2"],
    supportsPair: true,
    help: "Análisis supervisado: Scores 2D/3D, rendimiento CV (Accuracy / R² / Q² por componente), VIP Plot interactivo con tira High/Low por grupo y tabla embebida, Loadings y test de permutaciones (R²Y y Q²).",
    fields: [
      { key: "n_comp", label: "Components", default: 2, min: 1, max: 10 },
      { key: "cv_segments", label: "CV segments", default: 7, min: 2, max: 20 },
      { key: "permutations", label: "Permutations", default: 1000, min: 0, max: 2000 },
      { key: "vip_top_n", label: "Top VIP features", default: 15, min: 5, max: 50 },
      { key: "vip_threshold", label: "VIP cutoff", default: 1.0, min: 0, max: 5, step: 0.1 },
    ],
    bools: [
      { key: "show_ellipses", label: "95% confidence ellipses", default: true },
      { key: "show_labels", label: "Show sample labels", default: false },
    ],
  },
  oplsda: {
    title: "Orthogonal PLS-DA (OPLS-DA)",
    module: "oplsda",
    xy: ["p1", "o1"],
    supportsPair: true,
    requirePair: true,
    help: "Comparación de dos grupos separando variación predictiva (eje X) y ortogonal (eje Y). Incluye selector directo de par de grupos (sin tener que editar el dataset), S-Plot interactivo (p[1] vs p(corr)[1]), VIP con tira High/Low, Overview R²X/R²Y/Q² y permutaciones.",
    fields: [
      { key: "cv_segments", label: "CV segments", default: 7, min: 2, max: 20 },
      { key: "permutations", label: "Permutations", default: 1000, min: 0, max: 2000 },
      { key: "vip_top_n", label: "Top VIP features", default: 15, min: 5, max: 50 },
      { key: "vip_threshold", label: "VIP cutoff", default: 1.0, min: 0, max: 5, step: 0.1 },
      { key: "splot_pcorr", label: "S-plot |p(corr)|", default: 0.5, min: 0.1, max: 0.99, step: 0.05 },
    ],
    bools: [
      { key: "show_ellipses", label: "95% confidence ellipses", default: true },
      { key: "show_labels", label: "Show sample labels", default: false },
    ],
  },
  splsda: {
    title: "Sparse PLS-DA (sPLS-DA)",
    module: "splsda",
    xy: ["comp1", "comp2"],
    help: "PLS-DA que selecciona un número fijo de variables por componente (keepX): ideal para paneles cortos y firmas parsimoniosas.",
    fields: [
      { key: "n_comp", label: "Components", default: 2, min: 2, max: 5 },
      { key: "keep_x", label: "Features per component", default: 10, min: 2, max: 200 },
    ],
    bools: [
      { key: "show_ellipses", label: "95% confidence ellipses", default: true },
      { key: "show_labels", label: "Show sample labels", default: false },
    ],
  },
};

function ellipse(xs: number[], ys: number[]): [number[], number[]] | null {
  const n = xs.length;
  if (n < 3) return null;
  const mx = xs.reduce((a, b) => a + b, 0) / n;
  const my = ys.reduce((a, b) => a + b, 0) / n;
  let sxx = 0;
  let syy = 0;
  let sxy = 0;
  for (let i = 0; i < n; i++) {
    sxx += (xs[i] - mx) ** 2;
    syy += (ys[i] - my) ** 2;
    sxy += (xs[i] - mx) * (ys[i] - my);
  }
  sxx /= n - 1;
  syy /= n - 1;
  sxy /= n - 1;
  const tr = sxx + syy;
  const det = sxx * syy - sxy * sxy;
  const disc = Math.sqrt(Math.max(0, (tr * tr) / 4 - det));
  const l1 = tr / 2 + disc;
  const l2 = tr / 2 - disc;
  const theta = Math.abs(sxy) < 1e-12 ? (sxx >= syy ? 0 : Math.PI / 2) : Math.atan2(l1 - sxx, sxy);
  const r = Math.sqrt(5.991);
  const ex: number[] = [];
  const ey: number[] = [];
  for (let k = 0; k <= 60; k++) {
    const t = (2 * Math.PI * k) / 60;
    const a = r * Math.sqrt(Math.max(l1, 0)) * Math.cos(t);
    const b = r * Math.sqrt(Math.max(l2, 0)) * Math.sin(t);
    ex.push(mx + a * Math.cos(theta) - b * Math.sin(theta));
    ey.push(my + a * Math.sin(theta) + b * Math.cos(theta));
  }
  return [ex, ey];
}

export function ChemoPage({ kind, project, onDone }: { kind: Kind; project: string; onDone: () => void }) {
  const profile = useProfile();
  const spec = SPEC[kind];
  const [summary, setSummary] = useState<Summary | null>(null);
  const [values, setValues] = useState<Record<string, number>>(() =>
    Object.fromEntries(spec.fields.map((f) => [f.key, paramDefault(profile, spec.module, f.key, f.default)])),
  );
  const [boolVals, setBoolVals] = useState<Record<string, boolean>>(
    Object.fromEntries(spec.bools.map((f) => [f.key, f.default])),
  );
  const [groupA, setGroupA] = useState("");
  const [groupB, setGroupB] = useState("");

  const [busy, setBusy] = useState(false);
  const [runId, setRunId] = useState<string | null>(null);
  const [scores, setScores] = useState<ResultTable | null>(null);
  const [loadings, setLoadings] = useState<ResultTable | null>(null);
  const [vipTable, setVipTable] = useState<ResultTable | null>(null);
  const [splotTable, setSplotTable] = useState<ResultTable | null>(null);
  const [permanova, setPermanova] = useState<ResultTable | null>(null);
  const [stats, setStats] = useState<ResultTable | null>(null);
  const [figures, setFigures] = useState<string[]>([]);
  const [warnings, setWarnings] = useState<string[]>([]);
  const [tab, setTab] = useState("2D Scores");
  const [axes, setAxes] = useState<[string, string]>(spec.xy);
  const [axisZ, setAxisZ] = useState("");
  const [feature, setFeature] = useState<string | null>(null);
  const [error, setError] = useState<string | null>(null);
  const plotRef = useRef<HTMLDivElement>(null);

  const bioGroups = useMemo(
    () => (summary ? Object.keys(summary.groups).filter((g) => g !== "QC" && g !== "BLANK").sort() : []),
    [summary],
  );

  useEffect(() => {
    api.summary(project).then((s) => {
      setSummary(s);
      const gs = Object.keys(s.groups).filter((g) => g !== "QC" && g !== "BLANK").sort();
      if (spec.requirePair && gs.length >= 2) {
        setGroupA((a) => a || gs[0]);
        setGroupB((b) => b || gs[1]);
      }
    }).catch((e) => setError(e.message));
  }, [project, spec.requirePair]);

  const submit = async () => {
    if (!summary) return;
    setBusy(true);
    setError(null);
    try {
      const params: Record<string, unknown> = {
        block: summary.blocks[0].name,
        ...values,
        ...boolVals,
      };
      if (spec.supportsPair && groupA && groupB) {
        params.group_a = groupA;
        params.group_b = groupB;
      }
      const run = await followJob((await api.upsertStep(project, kind, spec.module, params)).job);
      const man = (await api.manifest(project, run)) as unknown as {
        steps: { id: string; figures?: Record<string, string[]>; warnings?: string[] }[];
      };
      const st = man.steps.find((s) => s.id === kind)!;
      setFigures(
        Object.values(st.figures ?? {})
          .flat()
          .filter((f) => f.endsWith(".svg"))
          .map((f) => f.replace(/^figures\//, "")),
      );
      setWarnings(([] as string[]).concat(st.warnings ?? []));
      const sc = await api.result(project, run, `${kind}__scores.parquet`, 10000);
      setScores(sc);
      const ld = await api.result(project, run, `${kind}__loadings.parquet`, 50000).catch(() => null);
      setLoadings(ld);
      if (kind === "pca") {
        setStats(await api.result(project, run, "pca__variance.parquet"));
        setPermanova(await api.result(project, run, "pca__permanova.parquet").catch(() => null));
        setVipTable(null);
        setSplotTable(null);
      } else if (kind === "splsda") {
        setStats(await api.result(project, run, "splsda__variance.parquet").catch(() => null));
        setPermanova(null);
        setVipTable(null);
        setSplotTable(null);
      } else {
        setStats(await api.result(project, run, `${kind}__summary.parquet`));
        setVipTable(await api.result(project, run, `${kind}__vip.parquet`, 50000).catch(() => null));
        setSplotTable(
          kind === "oplsda"
            ? await api.result(project, run, "oplsda__splot.parquet", 50000).catch(() => null)
            : null,
        );
        setPermanova(null);
      }
      const cList = sc.columns.filter((c) => c !== "sample_id" && c !== "group");
      setAxes([cList[0] ?? spec.xy[0], cList[1] ?? cList[0] ?? spec.xy[1]]);
      setAxisZ(cList[2] ?? cList[1] ?? cList[0] ?? "");
      setTab("2D Scores");
      setRunId(run);
      onDone();
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };

  const comps = useMemo(
    () => (scores ? scores.columns.filter((c) => c !== "sample_id" && c !== "group") : []),
    [scores],
  );
  const staticTabs = figures.filter((f) => !/_scores\.svg$/.test(f));
  const label = (f: string) =>
    f
      .replace(/^.*__/, "")
      .replace(/\.svg$/, "")
      .replace(/^(pca|plsda|oplsda|splsda)_/, "")
      .replace(/^\w/, (c) => c.toUpperCase());

  const interactiveTabs = useMemo(() => {
    const out: string[] = ["2D Scores"];
    if (comps.length >= 3) out.push("3D Scores");
    if (kind === "pca" && loadings) out.push("Biplot (Interactive)");
    if ((kind === "plsda" || kind === "oplsda") && vipTable) out.push("VIP (Interactive)");
    if (kind === "oplsda" && splotTable) out.push("S-Plot (Interactive)");
    return out;
  }, [comps.length, kind, loadings, vipTable, splotTable]);

  const isInteractiveTab = interactiveTabs.includes(tab);

  useEffect(() => {
    const el = plotRef.current;
    if (!el || !scores || !isInteractiveTab) return;
    const ci = (c: string) => scores.columns.indexOf(c);
    const groups = [...new Set(scores.rows.map((r) => String(r[ci("group")])))];
    const { layout, ink } = plotBase(spec.title);
    const varLabel = (c: string) => {
      if (kind !== "pca" || !stats) return c;
      const row = stats.rows.find((r) => r[0] === c);
      return row ? `${c} (${Number(row[1]).toFixed(1)} %)` : c;
    };

    if (tab === "2D Scores" || tab === "3D Scores") {
      const traces: unknown[] = [];
      const showEl = boolVals.show_ellipses !== false;
      const showLbl = Boolean(boolVals.show_labels);
      groups.forEach((g, j) => {
        const color = GROUP_COLORS[j % GROUP_COLORS.length];
        const rows = scores.rows.filter((r) => String(r[ci("group")]) === g);
        const xs = rows.map((r) => Number(r[ci(axes[0])]));
        const ys = rows.map((r) => Number(r[ci(axes[1])]));
        const ids = rows.map((r) => String(r[ci("sample_id")]));
        if (tab === "3D Scores") {
          const zCol = axisZ && comps.includes(axisZ) ? axisZ : comps[2] ?? axes[1];
          traces.push({
            type: "scatter3d",
            mode: showLbl ? "markers+text" : "markers",
            name: g,
            x: xs,
            y: ys,
            z: rows.map((r) => Number(r[ci(zCol)])),
            text: ids,
            marker: { color, size: 5 },
          });
        } else {
          if (showEl) {
            const e = ellipse(xs, ys);
            if (e) {
              traces.push({
                type: "scatter",
                mode: "lines",
                x: e[0],
                y: e[1],
                fill: "toself",
                fillcolor: color + "2E",
                line: { color: color + "00" },
                hoverinfo: "skip",
                showlegend: false,
              });
            }
          }
          traces.push({
            type: "scatter",
            mode: showLbl ? "markers+text" : "markers",
            name: g,
            x: xs,
            y: ys,
            text: ids,
            textposition: "top center",
            textfont: { size: 10 },
            hovertemplate: "%{text}<extra>" + g + "</extra>",
            marker: { color, size: 9, line: { color: "#111", width: 0.5 } },
          });
        }
      });
      const zCol = axisZ && comps.includes(axisZ) ? axisZ : comps[2] ?? axes[1];
      const lay =
        tab === "3D Scores"
          ? {
              ...layout,
              height: 560,
              scene: {
                xaxis: { title: { text: varLabel(axes[0]) } },
                yaxis: { title: { text: varLabel(axes[1]) } },
                zaxis: { title: { text: varLabel(zCol) } },
              },
            }
          : {
              ...layout,
              height: 520,
              xaxis: { ...layout.xaxis, title: { text: varLabel(axes[0]) } },
              yaxis: { ...layout.yaxis, title: { text: varLabel(axes[1]) } },
            };
      void Plotly.react(el, traces, lay, { displaylogo: false, responsive: true });
      return;
    }

    if (tab === "Biplot (Interactive)" && loadings) {
      const li = (c: string) => loadings.columns.indexOf(c);
      const axX = axes[0];
      const axY = axes[1];
      if (li(axX) < 0 || li(axY) < 0) return;
      const traces: unknown[] = [];
      const allSx: number[] = [];
      const allSy: number[] = [];
      groups.forEach((g, j) => {
        const color = GROUP_COLORS[j % GROUP_COLORS.length];
        const rows = scores.rows.filter((r) => String(r[ci("group")]) === g);
        const xs = rows.map((r) => Number(r[ci(axX)]));
        const ys = rows.map((r) => Number(r[ci(axY)]));
        allSx.push(...xs);
        allSy.push(...ys);
        if (boolVals.show_ellipses !== false) {
          const e = ellipse(xs, ys);
          if (e) {
            traces.push({
              type: "scatter",
              mode: "lines",
              x: e[0],
              y: e[1],
              fill: "toself",
              fillcolor: color + "24",
              line: { color: color + "00" },
              hoverinfo: "skip",
              showlegend: false,
            });
          }
        }
        traces.push({
          type: "scatter",
          mode: "markers",
          name: g,
          x: xs,
          y: ys,
          text: rows.map((r) => String(r[ci("sample_id")])),
          hovertemplate: "%{text}<extra>" + g + "</extra>",
          marker: { color, size: 8, line: { color: "#111", width: 0.5 } },
        });
      });

      const topN = Math.max(3, Number(values.top_loadings ?? 15));
      const ranked = loadings.rows
        .map((r) => ({
          id: String(r[li("feature_id")]),
          lx: Number(r[li(axX)]),
          ly: Number(r[li(axY)]),
          mag: Math.hypot(Number(r[li(axX)]), Number(r[li(axY)])),
        }))
        .sort((a, b) => b.mag - a.mag)
        .slice(0, topN);
      const maxS = Math.max(1e-6, ...allSx.map(Math.abs), ...allSy.map(Math.abs));
      const maxL = Math.max(1e-6, ...ranked.map((r) => Math.max(Math.abs(r.lx), Math.abs(r.ly))));
      const scale = (0.85 * maxS) / maxL;

      traces.push({
        type: "scatter",
        mode: "markers+text",
        name: `Top ${ranked.length} Loadings`,
        x: ranked.map((r) => r.lx * scale),
        y: ranked.map((r) => r.ly * scale),
        text: ranked.map((r) => r.id),
        customdata: ranked.map((r) => r.id),
        textposition: "top center",
        textfont: { size: 10, color: "#991B1B" },
        marker: { color: "#B2182B", size: 6, symbol: "diamond" },
        hovertemplate: "<b>%{text}</b><br>Click for Feature View<extra>Loading</extra>",
      });

      const annotations = ranked.map((r) => ({
        x: r.lx * scale,
        y: r.ly * scale,
        ax: 0,
        ay: 0,
        xref: "x",
        yref: "y",
        axref: "x",
        ayref: "y",
        showarrow: true,
        arrowhead: 2,
        arrowsize: 1,
        arrowwidth: 1.3,
        arrowcolor: "#B2182B",
      }));

      void Plotly.react(
        el,
        traces,
        {
          ...layout,
          title: { text: `PCA Interactive Biplot (top ${ranked.length} loadings)`, font: { color: ink } },
          height: 560,
          xaxis: { ...layout.xaxis, title: { text: varLabel(axX) } },
          yaxis: { ...layout.yaxis, title: { text: varLabel(axY) } },
          annotations,
        },
        { displaylogo: false, responsive: true },
      );
      (el as unknown as { on?: (e: string, f: (ev: { points?: { customdata?: string }[] }) => void) => void }).on?.(
        "plotly_click",
        (ev) => {
          const id = ev.points?.[0]?.customdata;
          if (id) setFeature(String(id));
        },
      );
      return;
    }

    if (tab === "VIP (Interactive)" && vipTable) {
      const vi = (c: string) => vipTable.columns.indexOf(c);
      const topN = Math.max(5, Number(values.vip_top_n ?? 15));
      const thr = Number(values.vip_threshold ?? 1.0);
      const meanCols = vipTable.columns.filter((c) => c.startsWith("mean_"));
      const top = [...vipTable.rows]
        .sort((a, b) => Number(b[vi("VIP")]) - Number(a[vi("VIP")]))
        .slice(0, topN)
        .reverse();
      const fids = top.map((r) => String(r[vi("feature_id")]));
      const vips = top.map((r) => Number(r[vi("VIP")]));
      const grpNames = meanCols.map((c) => c.replace(/^mean_/, ""));
      const zHeat = top.map((r) => {
        const vals = meanCols.map((c) => Number(r[vi(c)]));
        const mu = vals.reduce((a, b) => a + b, 0) / Math.max(1, vals.length);
        const sd = Math.sqrt(vals.reduce((a, b) => a + (b - mu) ** 2, 0) / Math.max(1, vals.length - 1));
        return vals.map((v) => (sd > 1e-9 ? (v - mu) / sd : 0));
      });

      const traces: unknown[] = [
        {
          type: "scatter",
          mode: "markers",
          name: "VIP score",
          x: vips,
          y: fids,
          customdata: fids,
          xaxis: "x",
          yaxis: "y",
          marker: {
            size: 10,
            color: vips.map((v) => (v >= thr ? "#B2182B" : "#3C5488")),
            line: { color: "#111", width: 0.6 },
          },
          hovertemplate: "<b>%{y}</b><br>VIP = %{x:.3f}<br>Click for Feature View<extra></extra>",
        },
      ];
      if (grpNames.length >= 2) {
        traces.push({
          type: "heatmap",
          z: zHeat,
          x: grpNames,
          y: fids,
          xaxis: "x2",
          yaxis: "y",
          zmin: -1.5,
          zmax: 1.5,
          colorscale: [
            [0, "#2166AC"],
            [0.5, "#F7F7F7"],
            [1, "#B2182B"],
          ],
          colorbar: { title: { text: "Level" }, tickvals: [-1.2, 1.2], ticktext: ["Low", "High"], len: 0.5 },
          hovertemplate: "<b>%{y}</b> (%{x}): z=%{z:.2f}<extra></extra>",
        });
      }

      void Plotly.react(
        el,
        traces,
        {
          ...layout,
          title: { text: `${kind.toUpperCase()} VIP Scores + Group Abundance Strip (top ${top.length})`, font: { color: ink } },
          height: Math.max(420, 24 * top.length + 140),
          showlegend: false,
          xaxis: { ...layout.xaxis, domain: grpNames.length >= 2 ? [0, 0.76] : [0, 1], title: { text: "VIP score" } },
          xaxis2: { domain: [0.8, 0.98], side: "top" },
          yaxis: { automargin: true },
          shapes: [
            {
              type: "line",
              x0: thr,
              x1: thr,
              y0: -0.5,
              y1: top.length - 0.5,
              xref: "x",
              yref: "y",
              line: { color: "#B2182B", width: 1.5, dash: "dash" },
            },
          ],
        },
        { displaylogo: false, responsive: true },
      );
      (el as unknown as { on?: (e: string, f: (ev: { points?: { customdata?: string; y?: string }[] }) => void) => void }).on?.(
        "plotly_click",
        (ev) => {
          const id = ev.points?.[0]?.customdata ?? ev.points?.[0]?.y;
          if (id) setFeature(String(id));
        },
      );
      return;
    }

    if (tab === "S-Plot (Interactive)" && splotTable) {
      const si = (c: string) => splotTable.columns.indexOf(c);
      const pThr = Number(values.splot_pcorr ?? 0.5);
      const vThr = Number(values.vip_threshold ?? 1.0);
      const hi: unknown[][] = [];
      const lo: unknown[][] = [];
      splotTable.rows.forEach((r) => {
        const pc = Math.abs(Number(r[si("pcorr1")]));
        const vp = Number(r[si("VIP")]);
        if (pc >= pThr && vp >= vThr) hi.push(r);
        else lo.push(r);
      });
      const mkTrace = (rs: unknown[][], name: string, color: string, showTxt: boolean) => ({
        type: "scatter",
        mode: showTxt && rs.length <= 35 ? "markers+text" : "markers",
        name,
        x: rs.map((r) => Number(r[si("p1")])),
        y: rs.map((r) => Number(r[si("pcorr1")])),
        text: rs.map((r) => String(r[si("feature_id")])),
        customdata: rs.map((r) => [String(r[si("feature_id")]), Number(r[si("VIP")]).toFixed(2)]),
        textposition: "top center",
        textfont: { size: 9 },
        marker: { color, size: showTxt ? 8 : 6, opacity: showTxt ? 0.9 : 0.55 },
        hovertemplate: "<b>%{customdata[0]}</b><br>p[1]=%{x:.3f}<br>p(corr)[1]=%{y:.3f}<br>VIP=%{customdata[1]}<extra></extra>",
      });
      void Plotly.react(
        el,
        [
          mkTrace(lo, "Other features", "#9AA3B8", false),
          mkTrace(hi, `|p(corr)| >= ${pThr} & VIP >= ${vThr} (${hi.length})`, "#B2182B", true),
        ],
        {
          ...layout,
          title: { text: "OPLS-DA Interactive S-Plot (click a feature for Feature View)", font: { color: ink } },
          height: 540,
          xaxis: { ...layout.xaxis, title: { text: "p[1] (Modeled covariance)" } },
          yaxis: { ...layout.yaxis, title: { text: "p(corr)[1] (Modeled correlation)" }, range: [-1.05, 1.05] },
          shapes: [
            { type: "line", x0: 0, x1: 1, xref: "paper", y0: pThr, y1: pThr, line: { dash: "dash", color: "#B2182B", width: 1 } },
            { type: "line", x0: 0, x1: 1, xref: "paper", y0: -pThr, y1: -pThr, line: { dash: "dash", color: "#B2182B", width: 1 } },
          ],
        },
        { displaylogo: false, responsive: true },
      );
      (el as unknown as { on?: (e: string, f: (ev: { points?: { customdata?: string[] }[] }) => void) => void }).on?.(
        "plotly_click",
        (ev) => {
          const cd = ev.points?.[0]?.customdata;
          if (cd?.[0]) setFeature(String(cd[0]));
        },
      );
    }
  }, [scores, stats, loadings, vipTable, splotTable, tab, axes, axisZ, comps, kind, spec.title, boolVals, values, isInteractiveTab]);

  const summaryText = () => {
    if (!stats || kind === "pca" || kind === "splsda") return null;
    const r = stats.rows[0];
    if (!r) return null;
    const v = (c: string) => Number(r[stats.columns.indexOf(c)]);
    const p = (c: string) => (Number.isNaN(v(c)) ? "—" : v(c).toPrecision(3));
    return `R2X ${v("R2X").toFixed(3)} · R2Y ${v("R2Y").toFixed(3)} · Q2 ${v("Q2").toFixed(3)} · p(R2Y) ${p("pR2Y")} · p(Q2) ${p("pQ2")}`;
  };
  const currentFigure = (tab.endsWith(".svg") ? tab : figures.find((f) => /_scores\.svg$/.test(f)) ?? figures[0] ?? "")
    .replace(/^.*?__/, "")
    .replace(/\.svg$/, "");

  const rankedVipRows = useMemo(() => {
    if (!vipTable) return [];
    const vi = vipTable.columns.indexOf("VIP");
    return [...vipTable.rows].sort((a, b) => Number(b[vi]) - Number(a[vi])).slice(0, 60);
  }, [vipTable]);

  return (
    <div className="grid gap-6">
      <section className="card">
        <h2 className="mb-1 text-lg font-semibold">{spec.title}</h2>
        <Help>{spec.help}</Help>

        {spec.supportsPair && bioGroups.length >= 2 && (
          <div className="mb-3 flex flex-wrap items-end gap-3">
            <div>
              <label className="label" htmlFor={`${kind}-ga`}>
                Group A {spec.requirePair ? "" : "(optional pair filter)"}
              </label>
              <select
                id={`${kind}-ga`}
                data-testid="c-group_a"
                className="field"
                value={groupA}
                onChange={(e) => setGroupA(e.target.value)}
              >
                {!spec.requirePair && <option value="">All groups</option>}
                {bioGroups.map((g) => (
                  <option key={g} value={g}>{g}</option>
                ))}
              </select>
            </div>
            <div>
              <label className="label" htmlFor={`${kind}-gb`}>
                Group B {spec.requirePair ? "" : "(optional pair filter)"}
              </label>
              <select
                id={`${kind}-gb`}
                data-testid="c-group_b"
                className="field"
                value={groupB}
                onChange={(e) => setGroupB(e.target.value)}
              >
                {!spec.requirePair && <option value="">All groups</option>}
                {bioGroups.map((g) => (
                  <option key={g} value={g}>{g}</option>
                ))}
              </select>
            </div>
          </div>
        )}

        <div className="flex flex-wrap items-end gap-3">
          {spec.fields.map((f) => (
            <div key={f.key}>
              <label className="label" htmlFor={`${kind}-${f.key}`}>{f.label}</label>
              <input
                id={`${kind}-${f.key}`}
                data-testid={`c-${f.key}`}
                type="number"
                className="field w-28"
                min={f.min}
                max={paramMax(profile, spec.module, f.key, f.max)}
                step={f.step ?? "any"}
                value={values[f.key]}
                onChange={(e) => setValues({ ...values, [f.key]: Number(e.target.value) })}
              />
            </div>
          ))}
          <button data-testid="submit-chemo" className="btn-primary" disabled={busy || !summary} onClick={submit}>
            {busy ? "Running…" : "Submit"}
          </button>
        </div>

        <div className="mt-3 flex flex-wrap gap-4 text-sm">
          {spec.bools.map((b) => (
            <label key={b.key} className="flex items-center gap-1.5">
              <input
                type="checkbox"
                data-testid={`c-${b.key}`}
                checked={Boolean(boolVals[b.key])}
                onChange={(e) => setBoolVals({ ...boolVals, [b.key]: e.target.checked })}
              />
              {b.label}
            </label>
          ))}
        </div>

        <ErrorBox error={error} />
        {warnings.map((w, i) => <p key={i} className="mt-2 text-sm text-warn">⚠ {w}</p>)}
      </section>

      {runId && scores && (
        <section className="card">
          {summaryText() && <p className="mb-3 text-sm font-medium" data-testid="model-summary">{summaryText()}</p>}
          <div className="mb-3 flex flex-wrap gap-2" role="tablist">
            {[...interactiveTabs, ...staticTabs].map((t) => {
              const tid = t.endsWith(".svg") ? label(t) : t.replace(/[^A-Za-z0-9]/g, "");
              return (
                <button
                  key={t}
                  role="tab"
                  aria-selected={tab === t}
                  data-testid={`tab-${tid}`}
                  onClick={() => setTab(t)}
                  className={`rounded-lg px-3 py-1 text-sm ${tab === t ? "bg-accent text-accent-ink" : "border border-line hover:bg-elevated"}`}
                >
                  {t.endsWith(".svg") ? `${label(t)} (SVG)` : t}
                </button>
              );
            })}
          </div>

          {(tab === "2D Scores" || tab === "Biplot (Interactive)") && comps.length >= 2 && (
            <div className="mb-2 flex flex-wrap gap-3 text-sm">
              {[0, 1].map((i) => (
                <label key={i} className="flex items-center gap-2">
                  {i ? "Y" : "X"}
                  <select
                    className="field py-1"
                    value={axes[i]}
                    onChange={(e) => setAxes(i ? [axes[0], e.target.value] : [e.target.value, axes[1]])}
                  >
                    {comps.map((c) => <option key={c}>{c}</option>)}
                  </select>
                </label>
              ))}
            </div>
          )}

          {tab === "3D Scores" && comps.length >= 3 && (
            <div className="mb-2 flex flex-wrap gap-3 text-sm">
              <label className="flex items-center gap-2">
                X
                <select className="field py-1" value={axes[0]} onChange={(e) => setAxes([e.target.value, axes[1]])}>
                  {comps.map((c) => <option key={c}>{c}</option>)}
                </select>
              </label>
              <label className="flex items-center gap-2">
                Y
                <select className="field py-1" value={axes[1]} onChange={(e) => setAxes([axes[0], e.target.value])}>
                  {comps.map((c) => <option key={c}>{c}</option>)}
                </select>
              </label>
              <label className="flex items-center gap-2">
                Z
                <select className="field py-1" data-testid="axis-z" value={axisZ} onChange={(e) => setAxisZ(e.target.value)}>
                  {comps.map((c) => <option key={c}>{c}</option>)}
                </select>
              </label>
            </div>
          )}

          {isInteractiveTab && <div ref={plotRef} data-testid="chemo-plot" />}
          {tab.endsWith(".svg") && (
            <img
              data-testid="chemo-static"
              className="mx-auto max-h-[680px] rounded-xl bg-white p-2"
              src={api.figureUrl(project, runId, tab)}
              alt={label(tab)}
            />
          )}

          <div className="mt-3 flex flex-wrap gap-2 text-sm">
            {figures.map((f) => (
              <a key={f} className="btn-ghost" href={api.figureUrl(project, runId, f)} download>{label(f)} · SVG</a>
            ))}
            {currentFigure && <ImageOptions project={project} runId={runId} step={kind} figure={currentFigure} />}
            {(kind === "plsda" || kind === "oplsda") && (
              <a className="btn-ghost" href={api.csvUrl(project, runId, `${kind}__vip.parquet`)} download>VIP · CSV</a>
            )}
            {kind === "oplsda" && splotTable && (
              <a className="btn-ghost" href={api.csvUrl(project, runId, "oplsda__splot.parquet")} download>S-Plot · CSV</a>
            )}
            {loadings && (
              <a className="btn-ghost" href={api.csvUrl(project, runId, `${kind}__loadings.parquet`)} download>Loadings · CSV</a>
            )}
            <a className="btn-ghost" href={api.csvUrl(project, runId, `${kind}__scores.parquet`)} download>Scores · CSV</a>
          </div>
        </section>
      )}

      {runId && kind === "pca" && permanova && permanova.rows.length > 0 && (
        <section className="card">
          <h3 className="mb-2 font-semibold">PERMANOVA (Global &amp; Pairwise)</h3>
          <div className="overflow-auto">
            <table className="w-full text-sm" data-testid="pca-permanova-table">
              <thead className="bg-surface text-left text-muted">
                <tr>
                  <th className="py-1.5 pr-3">Comparison</th>
                  <th className="py-1.5 pr-3">F-model</th>
                  <th className="py-1.5 pr-3">R²</th>
                  <th className="py-1.5 pr-3">p-value</th>
                  <th className="py-1.5 pr-3">FDR q</th>
                  <th className="py-1.5 pr-3">n</th>
                </tr>
              </thead>
              <tbody>
                {permanova.rows.map((r, i) => (
                  <tr key={i} className="border-t border-line">
                    <td className="py-1 pr-3 font-medium">{String(r[0])}</td>
                    <td className="py-1 pr-3 font-mono">{Number(r[1]).toFixed(2)}</td>
                    <td className="py-1 pr-3 font-mono">{Number(r[2]).toFixed(3)}</td>
                    <td className="py-1 pr-3 font-mono">{Number(r[3]).toPrecision(3)}</td>
                    <td className="py-1 pr-3 font-mono">{Number(r[4]).toPrecision(3)}</td>
                    <td className="py-1 pr-3">{String(r[5])}</td>
                  </tr>
                ))}
              </tbody>
            </table>
          </div>
        </section>
      )}

      {runId && vipTable && rankedVipRows.length > 0 && (
        <section className="card">
          <h3 className="mb-2 font-semibold">
            Important Features — VIP &amp; p(corr) (top {rankedVipRows.length}){" "}
            <span className="text-sm font-normal text-muted">(clic en una fila: Feature view)</span>
          </h3>
          <div className="max-h-[420px] overflow-auto">
            <table className="w-full text-sm" data-testid="chemo-vip-table">
              <thead className="sticky top-0 bg-surface text-left text-muted">
                <tr>
                  <th className="py-1.5 pr-3">Feature</th>
                  <th className="py-1.5 pr-3">VIP</th>
                  {vipTable.columns.includes("p_corr") && <th className="py-1.5 pr-3">p(corr)[1]</th>}
                  {vipTable.columns
                    .filter((c) => c.startsWith("mean_"))
                    .map((c) => (
                      <th key={c} className="py-1.5 pr-3">{c.replace(/^mean_/, "Mean ")}</th>
                    ))}
                </tr>
              </thead>
              <tbody>
                {rankedVipRows.map((r, i) => {
                  const fid = String(r[vipTable.columns.indexOf("feature_id")]);
                  const v = Number(r[vipTable.columns.indexOf("VIP")]);
                  const pcIdx = vipTable.columns.indexOf("p_corr");
                  const mCols = vipTable.columns.filter((c) => c.startsWith("mean_"));
                  return (
                    <tr
                      key={i}
                      className="cursor-pointer border-t border-line hover:bg-elevated"
                      onClick={() => setFeature(fid)}
                    >
                      <td className="py-1 pr-3 font-medium">{fid}</td>
                      <td className={`py-1 pr-3 font-mono ${v >= Number(values.vip_threshold ?? 1.0) ? "font-semibold text-accent" : ""}`}>
                        {v.toFixed(3)}
                      </td>
                      {pcIdx >= 0 && <td className="py-1 pr-3 font-mono">{Number(r[pcIdx]).toFixed(3)}</td>}
                      {mCols.map((c) => (
                        <td key={c} className="py-1 pr-3 font-mono">{Number(r[vipTable.columns.indexOf(c)]).toFixed(2)}</td>
                      ))}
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
