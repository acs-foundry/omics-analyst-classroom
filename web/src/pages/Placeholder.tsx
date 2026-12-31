import type { NavItem } from "../App";

export function Placeholder({ item }: { item: NavItem }) {
  return (
    <section className="card">
      <h2 className="mb-2 text-lg font-semibold">{item.label}</h2>
      <p className="text-sm text-muted">
        Esta página llega en el ticket <b>{item.ticket}</b> del plan. El motor y la receta ya están preparados para
        añadirla sin cambiar el resto.
      </p>
    </section>
  );
}
