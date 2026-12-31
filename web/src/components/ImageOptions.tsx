import { useEffect, useState } from "react";
import { api } from "../api";
import { ErrorBox } from "./ErrorBox";

// Graphics center: vuelve a pintar la figura en R con el formato, la resolución, el ancho y el estilo elegidos.
export function ImageOptions({ project, runId, step, figure }: { project: string; runId: string; step: string; figure: string }) {
  const [open, setOpen] = useState(false);
  const [format, setFormat] = useState("png");
  const [dpi, setDpi] = useState(300);
  const [width, setWidth] = useState(120);
  const [preset, setPreset] = useState("default");
  const [palette, setPalette] = useState("okabe_ito");
  const [styles, setStyles] = useState<{ presets: string[]; palettes: string[] }>({ presets: [], palettes: [] });
  const [file, setFile] = useState<string | null>(null);
  const [busy, setBusy] = useState(false);
  const [error, setError] = useState<string | null>(null);
  useEffect(() => {
    if (open && !styles.presets.length) api.styles().then(setStyles).catch(() => undefined);
  }, [open, styles.presets.length]);
  const render = async () => {
    setBusy(true);
    setError(null);
    setFile(null);
    try {
      const r = await api.render(project, runId, { step, figure, format, dpi, width_mm: width, preset, palette });
      setFile(r.file);
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };
  return (
    <>
      <button data-testid="image-options" className="btn-ghost" onClick={() => setOpen(true)}>🖼 Image options</button>
      {open && (
        <div role="dialog" aria-modal="true" aria-label="Image options" className="fixed inset-0 z-50 grid place-items-center bg-black/40 p-4" onClick={() => setOpen(false)}>
          <div className="card w-full max-w-md" onClick={(e) => e.stopPropagation()}>
            <h3 className="mb-3 font-semibold">Graphics center · {figure}</h3>
            <div className="grid grid-cols-2 gap-3">
              <div>
                <label className="label" htmlFor="ifmt">Format</label>
                <select id="ifmt" data-testid="img-format" className="field" value={format} onChange={(e) => setFormat(e.target.value)}>
                  <option value="png">PNG</option><option value="tiff">TIFF (LZW)</option><option value="svg">SVG</option><option value="pdf">PDF</option>
                </select>
              </div>
              <div>
                <label className="label" htmlFor="idpi">Resolution (dpi)</label>
                <select id="idpi" data-testid="img-dpi" className="field" value={dpi} disabled={format === "svg" || format === "pdf"} onChange={(e) => setDpi(Number(e.target.value))}>
                  {[72, 150, 300, 600].map((d) => <option key={d} value={d}>{d}</option>)}
                </select>
              </div>
              <div>
                <label className="label" htmlFor="iw">Width (mm)</label>
                <input id="iw" type="number" min={40} max={400} className="field" value={width} onChange={(e) => setWidth(Number(e.target.value))} />
                <p className="mt-1 text-xs text-muted">89 = 1 columna · 183 = 2 columnas</p>
              </div>
              <div>
                <label className="label" htmlFor="ipr">Style</label>
                <select id="ipr" data-testid="img-preset" className="field" value={preset} onChange={(e) => setPreset(e.target.value)}>
                  {styles.presets.map((p) => <option key={p}>{p}</option>)}
                </select>
              </div>
              <div className="col-span-2">
                <label className="label" htmlFor="ipa">Palette</label>
                <select id="ipa" className="field" value={palette} onChange={(e) => setPalette(e.target.value)}>
                  {styles.palettes.map((p) => <option key={p}>{p}</option>)}
                </select>
              </div>
            </div>
            <div className="mt-4 flex items-center gap-3">
              <button data-testid="img-render" className="btn-primary" disabled={busy} onClick={render}>{busy ? "Rendering…" : "Render"}</button>
              {file && <a data-testid="img-download" className="btn-ghost" href={api.figureUrl(project, runId, file)} download>Download {format.toUpperCase()}</a>}
              <button className="ml-auto text-sm text-muted" onClick={() => setOpen(false)}>Close</button>
            </div>
            <ErrorBox error={error} />
          </div>
        </div>
      )}
    </>
  );
}
