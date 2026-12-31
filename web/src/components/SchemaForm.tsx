import type { Json, JsonSchema } from "../api";

// Formulario generado desde el JSON Schema de un módulo: un módulo nuevo no necesita código de interfaz.
export function SchemaForm({
  schema,
  value,
  onChange,
  testid,
}: {
  schema: JsonSchema;
  value: Json;
  onChange: (v: Json) => void;
  testid: string;
}) {
  const props = schema.properties ?? {};
  const set = (k: string, v: unknown) => onChange({ ...value, [k]: v });
  return (
    <div className="grid gap-3 sm:grid-cols-2">
      {Object.entries(props).map(([key, p]) => {
        const id = `${testid}-${key}`;
        const current = value[key] ?? p.default;
        const label = (
          <label htmlFor={id} className="label" title={p.description}>
            {key}
            {schema.required?.includes(key) ? " *" : ""}
          </label>
        );
        if (p.type === "boolean") {
          return (
            <label key={key} className="flex items-center gap-2 text-sm" title={p.description}>
              <input id={id} data-testid={id} type="checkbox" checked={Boolean(current)} onChange={(e) => set(key, e.target.checked)} />
              {key}
            </label>
          );
        }
        if (p.enum) {
          return (
            <div key={key}>
              {label}
              <select id={id} data-testid={id} className="field" value={String(current ?? "")} onChange={(e) => set(key, e.target.value)}>
                {p.enum.map((o) => (
                  <option key={o}>{o}</option>
                ))}
              </select>
            </div>
          );
        }
        if (p.type === "array") {
          const lines = Array.isArray(current) ? (current as string[]) : [];
          return (
            <div key={key} className="sm:col-span-2">
              {label}
              <textarea
                id={id}
                data-testid={id}
                className="field font-mono"
                rows={Math.max(2, lines.length)}
                value={lines.join("\n")}
                onChange={(e) => set(key, e.target.value.split("\n").filter((l) => l.trim() !== ""))}
              />
              {p.description && <p className="mt-1 text-xs text-muted">{p.description}</p>}
            </div>
          );
        }
        const numeric = p.type === "number" || p.type === "integer";
        return (
          <div key={key}>
            {label}
            <input
              id={id}
              data-testid={id}
              className="field"
              type={numeric ? "number" : "text"}
              step={p.type === "integer" ? 1 : "any"}
              min={p.minimum}
              max={p.maximum}
              value={current === undefined || current === null ? "" : String(current)}
              onChange={(e) => set(key, numeric ? (e.target.value === "" ? undefined : Number(e.target.value)) : e.target.value)}
            />
          </div>
        );
      })}
    </div>
  );
}
