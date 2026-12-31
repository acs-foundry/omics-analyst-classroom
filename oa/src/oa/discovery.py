"""Descubrimiento de carpetas de proyectos (`omics_analyst/`) y de proyectos en las cápsulas del FW, sin entrar en
las zonas privadas ni en carpetas pesadas (runs, caché, datos de cada proyecto)."""

from __future__ import annotations

import os
import time
from pathlib import Path

from oa.mcp_server import is_private

SKIP = {
    ".git",
    "node_modules",
    "__pycache__",
    ".venv",
    "vault",
}  # dentro de un proyecto no se baja (se para en project.yaml)
DEFAULT_BASES = ("Projects/research/data", "Projects/dev/data")
_CACHE: dict[str, tuple[float, list[Path]]] = {}


def project_bases() -> list[Path]:
    env = os.environ.get("OA_PROJECT_BASES")
    raw = env.split(os.pathsep) if env else [str(Path.home() / b) for b in DEFAULT_BASES]
    return [Path(b).expanduser().resolve() for b in raw if b and Path(b).expanduser().is_dir()]


def _walk(base: Path, max_depth: int, want_dir: str | None) -> list[Path]:
    found: list[Path] = []
    base_depth = len(base.parts)
    for cur, dirs, files in os.walk(base):
        p = Path(cur)
        depth = len(p.parts) - base_depth
        if is_private(str(p)):
            dirs[:] = []
            continue
        if want_dir is None and "project.yaml" in files:
            found.append(p)
            dirs[:] = []  # un proyecto no contiene otros
            continue
        if want_dir is not None and p.name == want_dir:
            found.append(p)
            dirs[:] = []
            continue
        dirs[:] = sorted(d for d in dirs if d not in SKIP and not d.startswith(".") and depth < max_depth)
    return found


def omics_folders(max_depth: int = 6, ttl: float = 60) -> list[Path]:
    """Carpetas `omics_analyst/` de las cápsulas (caché de `ttl` segundos)."""
    key = "folders:" + os.pathsep.join(str(b) for b in project_bases())
    hit = _CACHE.get(key)
    if hit and time.time() - hit[0] < ttl:
        return hit[1]
    out = sorted({f for b in project_bases() for f in _walk(b, max_depth, "omics_analyst")})
    _CACHE[key] = (time.time(), out)
    return out


def projects_under(root: Path, max_depth: int = 8) -> list[str]:
    """Proyectos (carpetas con project.yaml) bajo `root`, como rutas relativas."""
    root = root.resolve()
    return sorted(str(p.relative_to(root)) for p in _walk(root, max_depth, None))
