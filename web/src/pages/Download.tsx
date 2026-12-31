import { useEffect, useState } from "react";
import { api } from "../api";
import { useProfile } from "../profile";
import { CraftbioExportPanel } from "../components/CraftbioExportPanel";
import { ErrorBox, Help } from "../components/ErrorBox";
import { StylePanel } from "../components/StylePanel";

interface RunInfo {
  run_id: string;
  created: string;
  confirmatory: boolean;
}
interface Manifest {
  steps: { id: string; module: string; outputs?: Record<string, unknown>; figures?: Record<string, string[]> }[];
}

const base = (p: string, r: string) => `/api/projects/${p}/runs/${r}`;

// Cabecera + pasos del commands.R; el núcleo autocontenido (largo) se resume en una línea.
function historyView(text: string): string {
  const lines = text.split("\n");
  const first = lines.findIndex((l) => l.startsWith("# --- paso"));
  if (first < 0) return text;
  const head = lines.slice(0, 8);
  return [...head, `# … núcleo autocontenido de ${first - head.length} líneas (está en el fichero descargable) …`, "", ...lines.slice(first)].join("\n");
}

// Página Download: todo lo del último run (cada Submit ejecuta la receta entera, así que el último run lo contiene todo).
export function DownloadPage({ project }: { project: string }) {
  const profile = useProfile();
  const [runs, setRuns] = useState<RunInfo[]>([]);
  const [run, setRun] = useState("");
  const [pngs, setPngs] = useState<string[]>([]);
  const [hasDe, setHasDe] = useState(false);
  const [chosen, setChosen] = useState<Set<string>>(new Set());
  const [commands, setCommands] = useState("");
  const [recipe, setRecipe] = useState("");
  const [busy, setBusy] = useState<string | null>(null);
  const [made, setMade] = useState<Record<string, string>>({});
  const [error, setError] = useState<string | null>(null);

  useEffect(() => {
    fetch(`/api/projects/${project}/runs`).then((r) => r.json()).then((rs: RunInfo[]) => {
      setRuns(rs);
      if (rs[0]) setRun(rs[0].run_id);
    }).catch((e) => setError(String(e)));
  }, [project]);

  useEffect(() => {
    if (!run) return;
    setMade({});
    (async () => {
      const man = (await api.manifest(project, run)) as unknown as Manifest;
      const figs = man.steps.flatMap((s) => Object.values(s.figures ?? {}).flat()).filter((f) => f.endsWith(".png")).map((f) => f.replace(/^figures\//, ""));
      setHasDe(man.steps.some((s) => s.outputs && ("de" in s.outputs || "ttest" in s.outputs)));
      setPngs(figs);
      setChosen(new Set(figs));
      setCommands(await (await fetch(`${base(project, run)}/files/commands.R`)).text());
      setRecipe(await (await fetch(`${base(project, run)}/files/recipe.yaml`)).text());
    })().catch((e) => setError(e.message));
  }, [project, run]);

  const make = async (kind: "html" | "docx" | "pptx") => {
    setBusy(kind);
    setError(null);
    try {
      const r = kind === "pptx"
        ? await fetch(`${base(project, run)}/pptx`, { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify({ figures: [...chosen] }) })
        : await fetch(`${base(project, run)}/report`, { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify({ format: kind }) });
      const j = await r.json();
      if (!r.ok) throw new Error(typeof j.detail === "string" ? j.detail : JSON.stringify(j.detail));
      setMade((m) => ({ ...m, [kind]: j.file }));
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(null);
    }
  };

  if (!runs.length) return <section className="card text-sm text-muted">Todavía no hay análisis: ejecuta alguno y vuelve aquí.</section>;
  const label = (f: string) => f.replace(/\.png$/, "").replace("__", " · ");
  return (
    <div className="grid gap-6">
      <section className="card">
        <h2 className="mb-1 text-lg font-semibold">Download</h2>
        <Help>El último run contiene todos los análisis de la receta. El zip incluye tablas (Parquet y CSV), figuras, manifiesto, receta y commands.R.</Help>
        <div className="flex flex-wrap items-end gap-3">
          <div>
            <label className="label" htmlFor="dl-run">Run</label>
            <select id="dl-run" className="field" value={run} onChange={(e) => setRun(e.target.value)}>
              {runs.map((r) => <option key={r.run_id} value={r.run_id}>{r.run_id}{r.confirmatory ? " · confirmatory" : ""}</option>)}
            </select>
          </div>
          <a data-testid="dl-zip" className="btn-primary" href={`${base(project, run)}/zip`} download>Download all (.zip)</a>
          {!profile.active && (
            <>
              <a data-testid="dl-vectorcraft" className="btn-ghost" href={api.vectorcraftPackUrl(project, run)} download>VectorCraft / ArtCraft SVG Pack (.zip)</a>
              <button data-testid="dl-html" className="btn-ghost" disabled={busy !== null} onClick={() => make("html")}>{busy === "html" ? "Generating…" : "Analysis report (HTML)"}</button>
              <button data-testid="dl-docx" className="btn-ghost" disabled={busy !== null} onClick={() => make("docx")}>{busy === "docx" ? "Generating…" : "Analysis report (DOCX)"}</button>
            </>
          )}
        </div>
        <div className="mt-3 flex flex-wrap gap-2 text-sm">
          {made.html && <a data-testid="dl-html-file" className="btn-ghost" href={`${base(project, run)}/files/report.html`} target="_blank" rel="noreferrer">Abrir informe HTML</a>}
          {made.docx && <a className="btn-ghost" href={`${base(project, run)}/files/report.docx`} download>Descargar informe DOCX</a>}
        </div>
        {!profile.active && hasDe && <CraftbioExportPanel project={project} runId={run} />}
        <ErrorBox error={error} />
      </section>
      <section className="card">
        <h3 className="mb-2 font-semibold">Figure style</h3>
        <p className="mb-2 text-sm text-muted">Preset de revista, paleta (todas aptas para daltónicos salvo «classic») y tema. Se guarda en la receta y regenera todas las figuras con un run nuevo; los resultados no cambian.</p>
        <StylePanel project={project} onRun={(r) => {
          setRuns((rs) => [{ run_id: r, created: "", confirmatory: false }, ...rs]);
          setRun(r);
        }} />
      </section>
      <section className="card">
        <h3 className="mb-2 font-semibold">Presentation (PPTX)</h3>
        <p className="mb-2 text-sm text-muted">Elige las figuras: portada, resumen del procesado, una diapositiva por figura y el R command history.</p>
        <div className="mb-3 grid gap-1 text-sm sm:grid-cols-2 lg:grid-cols-3">
          {pngs.map((f) => (
            <label key={f} className="flex items-center gap-2">
              <input type="checkbox" checked={chosen.has(f)} onChange={() => {
                const n = new Set(chosen);
                if (n.has(f)) n.delete(f);
                else n.add(f);
                setChosen(n);
              }} />
              {label(f)}
            </label>
          ))}
        </div>
        <div className="flex gap-2">
          <button data-testid="dl-pptx" className="btn-primary" disabled={busy !== null} onClick={() => make("pptx")}>{busy === "pptx" ? "Generating…" : "Create presentation"}</button>
          {made.pptx && <a data-testid="dl-pptx-file" className="btn-ghost" href={`${base(project, run)}/files/presentation.pptx`} download>Descargar PPTX</a>}
        </div>
      </section>
      <section className="card">
        <div className="mb-2 flex items-center gap-3">
          <h3 className="font-semibold">R command history</h3>
          <a className="btn-ghost ml-auto text-sm" href={`${base(project, run)}/files/commands.R`} download>commands.R</a>
          <a className="btn-ghost text-sm" href={`${base(project, run)}/files/recipe.yaml`} download>recipe.yaml</a>
          <a className="btn-ghost text-sm" href={`${base(project, run)}/files/manifest.json`} download>manifest.json</a>
        </div>
        <details>
          <summary className="cursor-pointer text-sm text-muted">Receta ({recipe.split("\n").length} líneas)</summary>
          <pre className="mt-2 max-h-72 overflow-auto rounded-xl bg-elevated p-3 text-xs">{recipe}</pre>
        </details>
        <pre data-testid="dl-commands" className="mt-3 max-h-96 overflow-auto rounded-xl bg-elevated p-3 text-xs">{historyView(commands)}</pre>
      </section>
    </div>
  );
}
