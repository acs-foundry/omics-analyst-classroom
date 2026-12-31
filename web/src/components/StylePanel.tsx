import { useEffect, useState } from "react";
import { api, followJob, type Recipe } from "../api";
import { ErrorBox } from "./ErrorBox";

// T41: estilo de la receta (preset, paleta, tema). Se guarda en recipe.yaml y un run nuevo regenera las figuras con
// los mismos resultados (regla 27).
export function StylePanel({ project, onRun }: { project: string; onRun: (run: string) => void }) {
  const [styles, setStyles] = useState<{ presets: string[]; palettes: string[] }>({ presets: [], palettes: [] });
  const [recipe, setRecipe] = useState<Recipe | null>(null);
  const [preset, setPreset] = useState("default");
  const [palette, setPalette] = useState("okabe_ito");
  const [theme, setTheme] = useState("light");
  const [busy, setBusy] = useState(false);
  const [error, setError] = useState<string | null>(null);
  useEffect(() => {
    api.styles().then(setStyles).catch(() => undefined);
    api.recipe(project).then((r) => {
      setRecipe(r);
      setPreset(r.style?.preset ?? "default");
      setPalette(r.style?.palette ?? "okabe_ito");
      setTheme(r.style?.theme ?? "light");
    }).catch(() => undefined);
  }, [project]);
  const apply = async () => {
    if (!recipe) return;
    setBusy(true);
    setError(null);
    try {
      await api.saveRecipe(project, { ...recipe, style: { preset, palette, theme } });
      onRun(await followJob((await api.startRun(project)).job));
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };
  return (
    <div className="flex flex-wrap items-end gap-3 text-sm" data-testid="style-panel">
      <label>Preset <select data-testid="style-preset" className="field ml-1 w-auto" value={preset} onChange={(e) => setPreset(e.target.value)}>{styles.presets.map((p) => <option key={p}>{p}</option>)}</select></label>
      <label>Palette <select data-testid="style-palette" className="field ml-1 w-auto" value={palette} onChange={(e) => setPalette(e.target.value)}>{styles.palettes.map((p) => <option key={p}>{p}</option>)}</select></label>
      <label>Theme <select className="field ml-1 w-auto" value={theme} onChange={(e) => setTheme(e.target.value)}><option value="light">light</option><option value="dark">dark</option></select></label>
      <button data-testid="style-apply" className="btn-ghost" disabled={busy || !recipe} onClick={apply}>{busy ? "Rendering…" : "Apply to all figures (new run)"}</button>
      <ErrorBox error={error} />
    </div>
  );
}
