import { useEffect, useState } from "react";

// Cronómetro del criterio 2: tiempo humano desde la primera subida hasta abrir el informe, sin el tiempo de cálculo.
// La fuente de verdad es el servidor (GET /api/projects/{p}/timer); aquí solo se consulta cada pocos segundos.
interface Timer { started: boolean; finished: boolean; human_s: number; compute_s: number; total_s: number; running?: boolean }

const fmt = (s: number) => `${Math.floor(s / 60)}:${String(Math.floor(s % 60)).padStart(2, "0")}`;

export function TimerChip({ project }: { project: string }) {
  const [t, setT] = useState<Timer | null>(null);
  useEffect(() => {
    let alive = true;
    const load = () => fetch(`/api/projects/${project}/timer`).then((r) => r.json()).then((j) => alive && setT(j)).catch(() => undefined);
    load();
    const id = window.setInterval(load, 3000);
    return () => {
      alive = false;
      window.clearInterval(id);
    };
  }, [project]);
  if (!t?.started) return null;
  const title = `Tiempo humano (criterio 2): desde la primera subida${t.finished ? " hasta abrir el informe" : ""}, sin los ${fmt(t.compute_s)} de cálculo. Total ${fmt(t.total_s)}.`;
  return (
    <span data-testid="timer" title={title} className={`chip ${t.finished ? (t.human_s < 300 ? "text-ok" : "text-warn") : ""}`}>
      ⏱ {fmt(t.human_s)}{t.running ? " · computing" : ""}{t.finished ? " ✓" : ""}
    </span>
  );
}
