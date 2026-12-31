// Icono SVG vectorial de microscopio científico con acento de color por dominio de la suite Analyst.
export type SuiteKind = "oa" | "la" | "ma" | "hub";

const PALETTES: Record<SuiteKind, { bg0: string; bg1: string; stroke: string; a0: string; a1: string; arm: string }> = {
  oa: { bg0: "#0f172a", bg1: "#1e1b4b", stroke: "#434c88", a0: "#38bdf8", a1: "#818cf8", arm: "#cbd5e1" },
  la: { bg0: "#05201c", bg1: "#0f3a34", stroke: "#1f6358", a0: "#34d399", a1: "#2dd4bf", arm: "#d1fae5" },
  ma: { bg0: "#220d1a", bg1: "#3f142a", stroke: "#7c2848", a0: "#fda4af", a1: "#f43f5e", arm: "#ffe4e6" },
  hub: { bg0: "#171329", bg1: "#2c1e45", stroke: "#5b4384", a0: "#fbbf24", a1: "#a78bfa", arm: "#ede9fe" },
};

export function MicroscopeIcon({
  suite = "oa",
  size = 32,
  className = "",
}: {
  suite?: SuiteKind;
  size?: number;
  className?: string;
}) {
  const p = PALETTES[suite];
  const uid = `ms-${suite}-${size}`;
  return (
    <svg
      xmlns="http://www.w3.org/2000/svg"
      viewBox="0 0 128 128"
      width={size}
      height={size}
      className={`shrink-0 ${className}`}
      role="img"
      aria-label={`${suite.toUpperCase()} Microscope`}
    >
      <defs>
        <linearGradient id={`${uid}-bg`} x1="0" y1="0" x2="1" y2="1">
          <stop offset="0" stopColor={p.bg0} />
          <stop offset="1" stopColor={p.bg1} />
        </linearGradient>
        <linearGradient id={`${uid}-beam`} x1="0" y1="0" x2="0" y2="1">
          <stop offset="0" stopColor={p.a0} stopOpacity="0.85" />
          <stop offset="1" stopColor={p.a1} stopOpacity="0.08" />
        </linearGradient>
        <linearGradient id={`${uid}-acc`} x1="0" y1="0" x2="1" y2="1">
          <stop offset="0" stopColor={p.a0} />
          <stop offset="1" stopColor={p.a1} />
        </linearGradient>
      </defs>
      <rect x="4" y="4" width="120" height="120" rx="28" fill={`url(#${uid}-bg)`} stroke={p.stroke} strokeWidth="3" />
      <circle cx="54" cy="76" r="24" fill={p.a0} opacity="0.13" />
      <polygon points="48,66 60,66 68,84 40,84" fill={`url(#${uid}-beam)`} />
      <path d="M68 42 C92 42 98 62 94 82 C91 94 82 100 68 100" fill="none" stroke={p.arm} strokeWidth="8.5" strokeLinecap="round" />
      <circle cx="91" cy="72" r="8" fill={p.bg0} stroke={`url(#${uid}-acc)`} strokeWidth="3" />
      <circle cx="91" cy="72" r="2.8" fill={p.a0} />
      <g transform="rotate(-18 56 46)">
        <rect x="46" y="16" width="16" height="8" rx="3" fill={`url(#${uid}-acc)`} />
        <rect x="48" y="23" width="12" height="36" rx="4" fill="#f8fafc" />
        <rect x="45" y="56" width="18" height="7" rx="3" fill="#94a3b8" />
        <rect x="50" y="62" width="8" height="9" rx="2" fill={`url(#${uid}-acc)`} />
      </g>
      <rect x="28" y="83" width="52" height="6" rx="3" fill="#e2e8f0" />
      <rect x="38" y="79" width="32" height="4" rx="2" fill={`url(#${uid}-acc)`} />
      <rect x="30" y="98" width="68" height="8" rx="4" fill={p.arm} />
    </svg>
  );
}
