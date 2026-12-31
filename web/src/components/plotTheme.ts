export function plotBase(title = "") {
  const css = getComputedStyle(document.documentElement);
  const ink = css.getPropertyValue("--ink").trim() || "#141824";
  const line = css.getPropertyValue("--line").trim() || "#e1e5ef";
  return {
    ink,
    line,
    layout: {
      title: { text: title, font: { size: 13, color: ink } },
      paper_bgcolor: "rgba(0,0,0,0)",
      plot_bgcolor: "rgba(0,0,0,0)",
      font: { family: "Inter Variable, system-ui, sans-serif", color: ink, size: 11 },
      xaxis: { gridcolor: line, zerolinecolor: line, automargin: true },
      yaxis: { gridcolor: line, zerolinecolor: line, automargin: true },
      margin: { l: 60, r: 16, t: 44, b: 48 },
    },
  };
}

export const GROUP_COLORS = ["#E64B35", "#4DBBD5", "#00A087", "#3C5488", "#F39B7F", "#8491B4", "#91D1C2", "#DC0000", "#7E6148", "#B09C85"];
