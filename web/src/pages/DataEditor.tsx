import { useEffect, useMemo, useState } from "react";
import { api, followJob } from "../api";
import { ErrorBox, Help } from "../components/ErrorBox";

export function DataEditorPage({ project, onDone }: { project: string; onDone: () => void }) {
  const [samples, setSamples] = useState<{ sample_id: string; group: string }[]>([]);
  const [exSamples, setExSamples] = useState<Set<string>>(new Set());
  const [exGroups, setExGroups] = useState<Set<string>>(new Set());
  const [exFeatures, setExFeatures] = useState<string[]>([]);
  const [query, setQuery] = useState("");
  const [hits, setHits] = useState<{ block: string; feature_id: string }[]>([]);
  const [busy, setBusy] = useState(false);
  const [msg, setMsg] = useState<string | null>(null);
  const [error, setError] = useState<string | null>(null);
  useEffect(() => {
    (async () => {
      setSamples(await api.samples(project));
      const rec = await api.recipe(project);
      const edit = rec.steps.find((s) => s.id === "edit");
      if (edit) {
        const p = edit.params as { exclude_samples?: string[]; exclude_groups?: string[]; exclude_features?: string[] };
        setExSamples(new Set(p.exclude_samples ?? []));
        setExGroups(new Set(p.exclude_groups ?? []));
        setExFeatures(p.exclude_features ?? []);
      }
    })().catch((e) => setError(e.message));
  }, [project]);
  useEffect(() => {
    if (query.length < 2) return setHits([]);
    const t = setTimeout(() => api.features(project, query).then(setHits).catch(() => undefined), 250);
    return () => clearTimeout(t);
  }, [project, query]);
  const groups = useMemo(() => [...new Set(samples.map((s) => s.group))], [samples]);
  const toggle = (set: Set<string>, v: string, setter: (s: Set<string>) => void) => {
    const n = new Set(set);
    if (n.has(v)) n.delete(v);
    else n.add(v);
    setter(n);
  };
  const submit = async () => {
    setBusy(true);
    setError(null);
    setMsg(null);
    try {
      const params = { exclude_samples: [...exSamples], exclude_groups: [...exGroups], exclude_features: exFeatures };
      if (!exSamples.size && !exGroups.size && !exFeatures.length) {
        await api.deleteStep(project, "edit");
        setMsg("Sin exclusiones: se ha quitado el paso de edición de la receta.");
      } else {
        await followJob((await api.upsertStep(project, "edit", "edit_exclude", params)).job);
        setMsg(`Excluidas ${exSamples.size} muestras, ${exGroups.size} grupos y ${exFeatures.length} features. Los análisis ya hechos se recalculan al volver a pulsar Submit.`);
      }
      onDone();
    } catch (e) {
      setError((e as Error).message);
    } finally {
      setBusy(false);
    }
  };
  return (
    <div className="grid gap-6">
      <section className="card">
        <h2 className="mb-1 text-lg font-semibold">Data Editor</h2>
        <Help>Excluye muestras atípicas, grupos que no quieres comparar o features concretas. Las exclusiones quedan en la receta: no se borra nada de los datos originales.</Help>
        <div className="mb-4">
          <div className="label">Groups</div>
          <div className="flex flex-wrap gap-2">
            {groups.map((g) => (
              <button key={g} data-testid={`exgroup-${g}`} onClick={() => toggle(exGroups, g, setExGroups)}
                className={`chip ${exGroups.has(g) ? "border-bad text-bad line-through" : ""}`}>{g}</button>
            ))}
          </div>
        </div>
        <div className="grid gap-6 lg:grid-cols-2">
          <div>
            <div className="label">Samples ({samples.length - exSamples.size} kept)</div>
            <div className="max-h-96 overflow-y-auto rounded-xl border border-line">
              <table className="w-full text-sm">
                <tbody>
                  {samples.map((s) => (
                    <tr key={s.sample_id} className={`border-t border-line ${exSamples.has(s.sample_id) || exGroups.has(s.group) ? "opacity-40" : ""}`}>
                      <td className="w-8 px-2 py-1">
                        <input type="checkbox" aria-label={`excluir ${s.sample_id}`} data-testid={`exsample-${s.sample_id}`} checked={exSamples.has(s.sample_id)} onChange={() => toggle(exSamples, s.sample_id, setExSamples)} />
                      </td>
                      <td className="font-mono">{s.sample_id}</td>
                      <td className="text-muted">{s.group}</td>
                    </tr>
                  ))}
                </tbody>
              </table>
            </div>
          </div>
          <div>
            <label className="label" htmlFor="fq">Features</label>
            <input id="fq" className="field" placeholder="Busca por identificador…" value={query} onChange={(e) => setQuery(e.target.value)} />
            <ul className="mt-2 max-h-40 overflow-y-auto text-sm">
              {hits.filter((h) => !exFeatures.includes(h.feature_id)).map((h) => (
                <li key={h.block + h.feature_id}>
                  <button className="text-accent hover:underline" onClick={() => setExFeatures([...exFeatures, h.feature_id])}>+ {h.feature_id}</button>
                  <span className="ml-2 text-xs text-muted">{h.block}</span>
                </li>
              ))}
            </ul>
            <div className="mt-2 flex flex-wrap gap-1">
              {exFeatures.map((f) => (
                <button key={f} className="chip border-bad text-bad" onClick={() => setExFeatures(exFeatures.filter((x) => x !== f))}>{f} ✕</button>
              ))}
            </div>
          </div>
        </div>
        <button data-testid="submit-editor" className="btn-primary mt-4" disabled={busy} onClick={submit}>{busy ? "Applying…" : "Submit"}</button>
        {msg && <p className="mt-3 text-sm text-ok" data-testid="editor-ok">{msg}</p>}
        <ErrorBox error={error} />
      </section>
    </div>
  );
}
