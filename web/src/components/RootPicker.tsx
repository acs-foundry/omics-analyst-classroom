import { useEffect, useState } from "react";

// Carpeta de proyectos activa: las `omics_analyst/` de las cápsulas del FW (descubiertas por el servidor)
// o una carpeta local personalizada (bloqueando zonas privadas del FW en servidor).
interface Root { path: string; label: string; n_projects: number }

export function RootPicker({ onChange }: { onChange?: () => void }) {
  const [roots, setRoots] = useState<Root[]>([]);
  const [current, setCurrent] = useState("");
  const [showCustom, setShowCustom] = useState(false);
  const [customPath, setCustomPath] = useState("");
  const [error, setError] = useState<string | null>(null);

  const load = () => {
    fetch("/api/roots").then((r) => r.json()).then((j) => {
      setRoots(j.roots ?? []);
      setCurrent(j.current ?? "");
    }).catch(() => setError("No pude leer las carpetas de proyectos."));
  };

  useEffect(() => {
    load();
  }, []);

  const pick = async (path: string, allowCustom = false) => {
    setError(null);
    const r = await fetch("/api/root", {
      method: "PUT",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify(allowCustom ? { path, allow_custom: true } : { path }),
    });
    const j = await r.json();
    if (!r.ok) return setError(j.detail ?? r.statusText);
    setCurrent(j.current);
    setShowCustom(false);
    setCustomPath("");
    load();
    onChange?.();
  };

  if (!roots.length) return null;
  return (
    <div className="card mb-6 grid gap-3" data-testid="root-picker">
      <div className="flex flex-wrap items-center gap-3">
        <label className="text-sm font-semibold" htmlFor="root-sel">Project folder</label>
        <select id="root-sel" data-testid="root-select" className="field w-auto min-w-80" value={current} onChange={(e) => void pick(e.target.value)}>
          {roots.map((r) => <option key={r.path} value={r.path}>{r.label} · {r.n_projects} project{r.n_projects === 1 ? "" : "s"}</option>)}
        </select>
        <button type="button" className="btn-ghost py-1.5 text-xs" onClick={() => setShowCustom((s) => !s)}>
          {showCustom ? "Cancel" : "Custom local folder…"}
        </button>
        <span className="text-xs text-muted">Carpeta <code>omics_analyst/</code> de cada cápsula o ruta local segura; compartida con Web y MCP.</span>
      </div>
      {showCustom && (
        <div className="flex flex-wrap items-center gap-2">
          <input
            className="field max-w-xl"
            placeholder="/ruta/local/a/carpeta_de_proyectos (sin zonas privadas del FW)"
            value={customPath}
            onChange={(e) => setCustomPath(e.target.value)}
          />
          <button type="button" className="btn-primary py-1.5 text-xs" disabled={!customPath.trim()} onClick={() => void pick(customPath.trim(), true)}>
            Use folder
          </button>
        </div>
      )}
      {error && <span className="text-sm text-bad">{error}</span>}
    </div>
  );
}
